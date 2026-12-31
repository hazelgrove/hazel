open Haz3lcore;

/* A paste can make a segment of tens of thousands of pieces, and a browser's
   stack has room for a few thousand frames. So no function that a paste goes
   through may recurse along a segment. The tests run with eight times that
   stack (run_node.sh), so each case first fills it but for what a browser has:
   there a frame for each of the [n] pieces overflows. That may also end the
   process, where the system's own limit is no higher. */
let n = 17_000;

/* Each call takes a quarter megabyte. Leave room for the native
   frames and the temporary stack used by apply as well as the test.
   Filling seven of eight MB can crash Node before it calls f.
   Twenty-six calls leave about 1.5 MB for full inputs; twenty-eight
   leave about 1 MB for the shorter quick inputs, still with room for
   coverage instrumentation. */
let on_limited_stack: (bool, unit => unit) => unit =
  Js_of_ocaml.Js.Unsafe.js_expr(
    {|(function (short, f) {
        const args = new Array(32500).fill(0);
        const go = (calls) =>
          calls === 0
            ? f(0)
            : (function () { return go(calls - 1); }).apply(null, args);
        return go(short ? 28 : 26);
      })|},
  );

let on_a_browser_s_stack = f => on_limited_stack(false, f);

/* Whether a function with a frame for each item, and nothing else in it,
   overflows there. In a process of its own, which that can end. */
let overflows: int => bool = {
  let run: (int, (bool, unit => unit) => unit) => Js_of_ocaml.Js.t(bool) =
    Js_of_ocaml.Js.Unsafe.js_expr(
      {|(function (n, fill) {
        const script =
          "let list = 0; for (let i = 0; i < " + n + "; i++) list = [list];" +
          "const length = (l) => l === 0 ? 0 : 1 + length(l[0]);" +
          "(" + fill + ")(false, () => length(list));";
        return require("node:child_process").spawnSync(
          process.execPath, ["--stack-size=8192", "-e", script]).status !== 0;
      })|},
    );
  n => Js_of_ocaml.Js.to_bool(run(n, on_limited_stack));
};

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
let unfinished = lazy(open_definitions(n));

let safe = (~speed=`Quick, ~short=false, name, f) =>
  Alcotest.test_case(name, speed, () =>
    switch (on_limited_stack(short, f)) {
    | () => ()
    | exception Stack_overflow => Alcotest.fail("stack overflow")
    }
  );
let on_each = (segs: list(Lazy.t(Segment.t)), f, ()) =>
  List.iter(~f=seg => ignore(f(Lazy.force(seg))), segs);

let remold_tests =
  List.map(
    ~f=
      ((speed, sort)) =>
        safe(
          ~speed,
          "remold at " ++ Sort.show(sort),
          on_each([words, lines, definition], Segment.remold(_, sort)),
        ),
    /* A program has mostly the first three. */
    [
      (`Quick, Sort.Exp),
      (`Quick, Pat),
      (`Quick, Typ),
      (`Slow, TPat),
      (`Slow, Rul),
      (`Slow, Mod),
      (`Slow, Sig),
      (`Slow, MPat),
      (`Slow, Hyp),
      (`Slow, Label),
      (`Slow, Drv(Exp)),
    ],
  );

let read_after_an_edit = n => {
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
  let count = n / 2;
  List.iter(
    [
      names(count),
      [tile(["-"]), ...repeat(~count, () => [tile([","]), tile(["-"])])],
      repeat(~count, a_let) @ [tile(["a"])],
      open_definitions(n),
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

/* Keep all three sorts on the same shard as the pieces they share. */
let labels = (~short=false, name, seg) =>
  safe(
    ~short,
    "remold labels, and a child with none: " ++ name,
    on_each([seg], seg =>
      List.iter([Sort.Typ, Pat, Exp], ~f=sort =>
        ignore(Segment.remold(seg, sort))
      )
    ),
  );

/* Keep enough pieces per byte of stack to catch a non-tail call in
   remold_typ. The full run still remolds all [n] pieces. */
let repeated_labels = (name, pattern) => {
  let short = QuickAndSlow.is_quick_run;
  let count = (short ? 4_800 : n) / List.length(pattern);
  labels(
    ~short,
    name,
    lazy(
      List.concat(
        List.init(count, ~f=_ => List.map(pattern, ~f=word => tile([word]))),
      )
    ),
  );
};

let tests = (
  "Long segments",
  [
    /* Slow, as the overflow may crash the process and leave a core dump. */
    Alcotest.test_case("a frame for each piece is too much", `Slow, () =>
      Alcotest.(
        check(
          list(bool),
          "overflows with ten pieces, and with all",
          [false, true],
          List.map(~f=overflows, [10, n]),
        )
      )
    ),
  ]
  @ remold_tests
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
    repeated_labels("projections", [".", "a"]),
    repeated_labels("entries", ["a", "=", "b", ","]),
    labels(
      "child",
      lazy([
        Piece.mk_tile(
          Form.classify_label(Exp, ["(", ")"]),
          [Lazy.force(words)],
        ),
      ]),
    ),
    labels(
      "trailing spaces",
      lazy([tile(["a"]), ...repeat(() => [space(), space()])]),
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
    safe(~speed=`Slow, "put unfinished forms together", () =>
      ignore(
        Relatives.reassemble({
          siblings: ([], Lazy.force(unfinished)),
          ancestors: [],
        }),
      )
    ),
    safe(
      ~speed=`Slow,
      "rescan unfinished forms",
      on_each([unfinished], Segment.rescan),
    ),
    Alcotest.test_case(
      "loose in shards without an opener stop a backward search",
      `Quick,
      () => {
        let (form, sort) =
          Form.classify_label(Sort.Exp, ["let", "=", "in"]);
        let loose = () =>
          List.hd_exn(Tile.split_shards(Id.mk(), form, sort, [2]))
          |> Tile.to_piece;
        let n = 512;
        let orphans = List.init(n, ~f=_ => loose());
        let before = Segment.pieces_searched^;
        let scanned = Segment.rescan(orphans);
        let searched = Segment.pieces_searched^ - before;
        Alcotest.(check(bool))(
          "unchanged",
          true,
          phys_equal(orphans, scanned),
        );
        Alcotest.(check(bool))("linear search", true, searched <= 3 * n);
      },
    ),
    Alcotest.test_case(
      "a loose in passes a nested definition all the way to its first shard",
      `Quick,
      () => {
        let (form, sort) =
          Form.classify_label(Sort.Exp, ["let", "=", "in"]);
        let (member, mod_sort) =
          Form.classify_label(Sort.Mod, ["let", "="]);
        let loose = () =>
          List.hd_exn(Tile.split_shards(Id.mk(), form, sort, [2]))
          |> Tile.to_piece;
        let outer = Id.mk();
        let inner = Id.mk();
        let binding = (id, f, s, x) => {
          let shard = i =>
            List.hd_exn(Tile.split_shards(id, f, s, [i])) |> Tile.to_piece;
          [shard(0), tile([x]), shard(1)];
        };
        let first = binding(outer, member, mod_sort, "x");
        let check = (name, inside) => {
          let pieces =
            Segment.rescan(first @ inside @ [tile(["y"]), loose()]);
          Alcotest.(check(bool))(
            name,
            true,
            Id.equal(Piece.id(List.last_exn(pieces)), outer),
          );
        };
        let last =
          List.hd_exn(Tile.split_shards(inner, form, sort, [2]))
          |> Tile.to_piece;
        check(
          "already paired",
          binding(inner, form, sort, "y") @ [tile(["1"]), last],
        );
        check(
          "both loose",
          binding(inner, member, mod_sort, "y") @ [tile(["1"]), loose()],
        );
      },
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
    /* No sort has a form for `===`, so what was before it says the sort. */
    safe(
      "the sort at the caret, after unknown operators",
      on_each(
        [lazy(repeat(() => [tile(["==="]), space()]))],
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
          SpaceNormalize.go(~canonicalize=true, seg);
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
    safe("triples of a long chain", () =>
      ignore(
        Util.Aba.aba_triples(
          Util.Aba.mk(List.init(n + 1, ~f=Fn.id), List.init(n, ~f=Fn.id)),
        ),
      )
    ),
  ],
);
