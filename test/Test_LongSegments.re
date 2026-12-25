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
    safe("reassemble many incomplete tiles linearly", () => {
      /* Many incomplete tiles (such as module members below an open form):
         an O(n^2) reassemble stalls here; linear reassemble finishes in ms. */
      let count = 2000;
      let (form, sort) = Form.classify_label(Sort.Exp, ["let", "=", "in"]);
      let split_lets =
        List.concat(
          List.init(
            count,
            ~f=_ => {
              let id = Id.mk();
              let shards = Tile.split_shards(id, form, sort, [0, 1]);
              [
                Piece.Tile(List.nth_exn(shards, 0)),
                tile(["a"]),
                Piece.Tile(List.nth_exn(shards, 1)),
                tile([";"]),
              ];
            },
          ),
        );
      let t0 = Stdlib.Sys.time();
      let reassembled = Segment.reassemble(split_lets);
      let ms = (Stdlib.Sys.time() -. t0) *. 1000.;
      Alcotest.(check(int))(
        "pieces reassembled",
        count * 2,
        List.length(reassembled),
      );
      Alcotest.(check(bool))(
        "linear reassemble under 2s",
        true,
        Float.(ms < 2000.),
      );
    }),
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
