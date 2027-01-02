open Haz3lcore;

/* A paste can make a segment of tens of thousands of pieces, and a browser's
   stack has room for a few thousand frames. So no function that a paste goes
   through may recurse along a segment. The tests run with eight times that
   stack (run_node.sh), so leave about 1 MB for the test. Each of 28 calls
   takes about a quarter MB. Allow for native frames and apply's temporary
   stack too: filling more can crash Node before it calls f.

   We test that Hazel finishes. Stack capacity varies even between runs:
   with 28 calls on arm64, one frame per piece overflowed by 10,644 pieces
   on Node 24 and by 13,000 on 27.0.0-alpha.0.6.0, even with compilation.
   To recount, vary the depth of nested [list] around 0 under this filler
   in fresh node --stack-size=8192 runs of len = l => l ? 1 + len(l[0]) : 0. */
let n = 17_000;
let on_limited_stack: (unit => unit) => unit =
  Js_of_ocaml.Js.Unsafe.js_expr(
    {|(function (f) {
        const args = new Array(32500).fill(0);
        const go = (calls) =>
          calls === 0
            ? f(0)
            : (function () { return go(calls - 1); }).apply(null, args);
        return go(28);
      })|},
  );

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
let spaces = lazy(List.init(n, ~f=_ => space()));
let lines = lazy(repeat(() => [linebreak(), space()]));
let definition = lazy([opening(["let", "=", "in"]), ...Lazy.force(words)]);
/* Definitions with neither `=` nor `in`, one on each line */
let open_definitions = count =>
  repeat(~count, () =>
    [opening(["let", "=", "in"]), space(), tile(["a"]), linebreak()]
  );
let unfinished = lazy(open_definitions(n));

let safe = (~speed=`Quick, name, f) =>
  Alcotest.test_case(name, speed, () =>
    switch (on_limited_stack(f)) {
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
let labels = (name, seg) =>
  safe(
    "remold labels, and a child with none: " ++ name,
    on_each([seg], seg =>
      List.iter([Sort.Typ, Pat, Exp], ~f=sort =>
        ignore(Segment.remold(seg, sort))
      )
    ),
  );

/* All three sorts traverse trailing spaces. Keep the shorter examples
   cheap while still making them [n] pieces long. */
let pad = seg => seg @ List.drop(Lazy.force(spaces), List.length(seg));

let repeated_labels = (name, pattern) => {
  let quick = QuickAndSlow.is_quick_run;
  let count = (quick ? 4_800 : n) / List.length(pattern);
  labels(
    name,
    lazy({
      let seg =
        repeat(~count, () => List.map(pattern, ~f=word => tile([word])));
      quick ? pad(seg) : seg;
    }),
  );
};

let tests = (
  "Long segments",
  remold_tests
  @ [
    safe(
      "remold a pattern and a type inside an expression",
      on_each(
        [
          lazy([
            tile(["a"]),
            tile([":"]),
            ...pad(repeat(() => [tile(["B"])])),
          ]),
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
    labels("trailing spaces", lazy([tile(["a"]), ...Lazy.force(spaces)])),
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
        [words, lazy(repeat(() => [tile([","]), tile(["-2"])])), spaces],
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
    Alcotest.test_case("read a whole text after an edit", `Quick, () =>
      read_after_an_edit(200)
    ),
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
    /* Deleting a closing delimiter in the middle of a long module reopens
       forms across the remaining members. Counting seen tokens at each step
       made visits grow with the square of the number of members. */
    Alcotest.test_case(
      "backspace over closing paren in a module counts tokens linearly",
      `Quick,
      () => {
        let visits_at = m => {
          let members =
            List.init(m, ~f=i => Printf.sprintf("let x%d = (%d);", i, i))
            |> String.concat(~sep="\n");
          let z = AtOnce.zipper("module M = {\n" ++ members ++ "\n} in M.x0");
          let mid = string_of_int(m / 2);
          let rec find_paren = (seg: Segment.t) =>
            List.find_map(
              seg,
              ~f=
                fun
                | Piece.Tile({
                    form: Compound(Parens),
                    children: [[Tile({ form: Tok(tok), _ })]],
                    id,
                    _,
                  })
                    when String.equal(tok, mid) =>
                  Some(id)
                | Tile(t) => List.find_map(t.children, ~f=find_paren)
                | Grout(_)
                | Secondary(_)
                | Projector(_) => None,
            );
          let id = Option.value_exn(find_paren(Zipper.unselect_and_zip(z)));
          let z = Option.value_exn(Move.jump_to_side_of_id(Right, z, id));
          let syntax = CachedSyntax.init(z);
          let (res, visits) =
            WorkCount.counted(Segment.tokens_counted, () =>
              Test_Editing.perform_one(
                ~statics=CachedStatics.empty,
                ~syntax,
                Action.Destruct(Local(Left, ByChar)),
                z,
              )
            );
          let z' =
            Result.ok_or_failwith(
              Result.map_error(res, ~f=Action.Failure.show),
            );
          Alcotest.(check(bool))(
            "deleted closing paren",
            true,
            String.is_substring(
              Printer.of_segment(Zipper.unselect_and_zip(z')),
              ~substring=Printf.sprintf("let x%d = (%d;", m / 2, m / 2),
            ),
          );
          visits;
        };
        WorkCount.check_growth(
          ~n=100,
          ~growth=3,
          ~strict=true,
          ~what="count_tokens visits",
          visits_at,
        );
      },
    ),
    /* When every form stays, `reopen_forms` must not walk tile children to
       maintain a token count it never reads (pasting lists or settling deeply
       nested delimiters would otherwise walk children at every level). */
    Alcotest.test_case(
      "settling without reopening counts no tokens",
      `Quick,
      () => {
        let nested_parens = depth => {
          let rec wrap = (d, seg) =>
            d <= 0
              ? seg
              : wrap(
                  d - 1,
                  [
                    Piece.mk_tile(
                      Form.classify_label(Sort.Exp, ["(", ")"]),
                      [seg],
                    ),
                  ],
                );
          wrap(depth, [tile(["0"])]);
        };
        let ((_, read_again), nested_visits) =
          WorkCount.counted(Segment.tokens_counted, () =>
            Segment.settle_reading(~was=[], nested_parens(200), Sort.Exp)
          );
        Alcotest.(check(bool))("nested stayed", false, read_again);
        Alcotest.(check(int))("nested visits", 0, nested_visits);
        let list_text =
          "["
          ++ (List.init(64, ~f=string_of_int) |> String.concat(~sep=", "))
          ++ "]";
        let (parsed, parse_visits) =
          WorkCount.counted(Segment.tokens_counted, () =>
            FastParse.of_text(~root=Exp, list_text)
          );
        Alcotest.(check(bool))("parsed list", true, Option.is_some(parsed));
        Alcotest.(check(int))("parse visits", 0, parse_visits);
      },
    ),
  ],
);
