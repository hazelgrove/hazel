open Haz3lcore;

/* A paste can make a segment of tens of thousands of pieces, and a browser's
   stack has room for a few thousand frames. So no function that a paste goes
   through may recurse along a segment. The tests run with eight times that
   stack (run_node.sh), so each case first fills it but for what a browser has:
   there a frame for each of the [n] pieces overflows. That may also end the
   process, where the system's own limit is no higher. */
let n = 12_500;

/* Fourteen calls of 65,000 arguments leave about one megabyte of the
   eight. For a quarter as many pieces, leave a quarter megabyte instead
   (16 calls of 63,488 eight-byte arguments take 7.75 MiB). */
let on_limited_stack: (bool, unit => unit) => unit =
  Js_of_ocaml.Js.Unsafe.js_expr(
    {|(function (quarter, f) {
        const args = new Array(quarter ? 63488 : 65000).fill(0);
        const go = (calls) =>
          calls === 0
            ? f(0)
            : (function () { return go(calls - 1); }).apply(null, args);
        return go(quarter ? 16 : 14);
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

let safe = (~quarter=false, name, f) =>
  Alcotest.test_case(name, `Quick, () =>
    switch (on_limited_stack(quarter, f)) {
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

/* Keep all three sorts on the same shard as the pieces they share. */
let labels = (~quarter=false, name, seg) =>
  safe(
    ~quarter,
    "remold labels, and a child with none: " ++ name,
    on_each([seg], seg =>
      List.iter([Sort.Typ, Pat, Exp], ~f=sort =>
        ignore(Segment.remold(seg, sort))
      )
    ),
  );

/* Keep enough pieces per byte of stack to catch a non-tail call in
   remold_typ. The full run still remolds the original 12,500 pieces. */
let repeated_labels = (name, pattern) => {
  let quarter = QuickAndSlow.is_quick_run;
  let count = (quarter ? 3_200 : n) / List.length(pattern);
  labels(
    ~quarter,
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
    safe("triples of a long chain", () =>
      ignore(
        Util.Aba.aba_triples(
          Util.Aba.mk(List.init(n + 1, ~f=Fn.id), List.init(n, ~f=Fn.id)),
        ),
      )
    ),
  ],
);
