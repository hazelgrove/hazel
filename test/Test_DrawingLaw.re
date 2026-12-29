open Haz3lcore;
module Edit = Test_CompletionLaw;
module Order = Test_TypingOrder;
let require = Edit.require;

/* A row ends in a freshly allocated display newline. Its id belongs
   to neither input. Compare the actual newlines with the other ids. */
let same_piece = (a, b) =>
  Poly.equal(a, b) || Piece.is_linebreak(a) && Piece.is_linebreak(b);

/* Every row has the same width, contents, position and line number. */
let same_rows = (m: Measured.t, whole: Measured.t) =>
  Measured.Rows.equal(Poly.equal, m.rows, whole.rows)
  && List.equal(List.equal(same_piece), m.piece_rows, whole.piece_rows)
  && Poly.equal(Measured.line_numbers(m), Measured.line_numbers(whole));

/* Every source id, including the ones just deleted, gives the same
   span and the same individual shard positions. */
let same_places = (ids, m, whole) =>
  List.for_all(ids, ~f=id =>
    Poly.equal(
      Measured.find_opt_by_id(id, m),
      Measured.find_opt_by_id(id, whole),
    )
    && Poly.equal(Measured.shards(id, m), Measured.shards(id, whole))
    && Poly.equal(Measured.secondary(id, m), Measured.secondary(id, whole))
    && Poly.equal(Measured.projector(id, m), Measured.projector(id, whole))
  );

let check = (prior, seg, shapes, drawers, m) => {
  let whole = Measured.of_segment(seg, shapes, drawers);
  require("row contents and line numbers", same_rows(m, whole));
  require(
    "positions and shards",
    same_places(Segment.ids(seg) @ prior, m, whole),
  );
};

let observations = QuickAndSlow.aim(~minimum=200, "states compared");
let observe = (prior, s: CachedSyntax.t) => {
  check(prior, s.segment, s.shape_map, s.refractor_rows, s.measured);
  QuickAndSlow.reach(observations);
  s;
};

/* A key can leave an unfinished or unchanged program. Compare every prefix. */
let sequence = ((root, text, actions)) => {
  let z = String.is_empty(text) ? Zipper.init() : Edit.loaded(~root, text);
  ignore(
    List.fold(
      actions,
      ~init=(z, observe([], CachedSyntax.init(z))),
      ~f=((z, syntax), a) => {
        let next = Order.perform_at(~root, ~syntax, z, a);
        let fresh =
          CachedSyntax.calculate(
            ~show_implicit_quantifiers=false,
            next,
            Id.Map.empty,
            Id.Map.empty,
            CachedSyntax.mark_old(syntax),
          );
        (next, observe(Segment.ids(syntax.segment), fresh));
      },
    ),
  );
  true;
};

let edits = size =>
  QCheck.make(Order.gen_actions(~size), ~print=Edit.show_edit);
let law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=150,
    ~slow_cases=edits(5),
    ~aims=[observations],
    "each edited layout agrees with whole measurement",
    edits(2),
    sequence,
  );

/* Moving a complete line must keep its local work and change its origin. */
let shifted = () => {
  let row = Test_Memo.parse_segment("1\n");
  let before = [Piece.mk_secondary(Id.mk(), "\n"), ...row];
  let after = [Piece.mk_secondary(Id.mk(), "\n"), ...before];
  let measure = seg =>
    Measured.of_program_segment(seg, Id.Map.empty, Id.Map.empty);
  let old = measure(before);
  ignore(measure(Test_Memo.parse_segment("another editor")));
  let now =
    Measured.of_program_segment(
      ~previous=old,
      after,
      Id.Map.empty,
      Id.Map.empty,
    );
  let get = m => Measured.line_at(row, m) |> Option.value_exn |> fst;
  Alcotest.(
    check(bool, "line shared", true, phys_equal(get(old), get(now)))
  );
  check(Segment.ids(before), after, Id.Map.empty, Id.Map.empty, now);
};

/* Changes to a fold and to a drawer can move the same untouched suffix. */
let reshaped = () => {
  let z =
    PersistentZipper.parse_text(
      ~source="draw",
      ~root=Exp,
      "let a = 1 in\nlet b = ^^fold(2) in\nb",
    )
    |> Option.value_exn;
  let s = CachedSyntax.init(z);
  let tile = Test_HighlightProjector.tile("b", s.segment) |> Option.value_exn;
  Alcotest.(check(int, "one fold", 1, Id.Map.length(s.projectors)));
  let previous = ref(s.measured);
  List.iter(
    ProjectorCore.Shape.[Inline, Block(2), Tab(2), Tab(2), Block(1)],
    ~f=vertical => {
      let shapes =
        Id.Map.map(s.projectors, ~f=_ =>
          ProjectorCore.Shape.{
            horizontal: 3,
            vertical,
          }
        );
      List.iter(
        [0, 3, 1],
        ~f=height => {
          let drawers = Id.Map.singleton(tile, height);
          let m =
            Measured.of_program_segment(
              ~previous=previous^,
              s.segment,
              shapes,
              drawers,
            );
          previous := m;
          check([], s.segment, shapes, drawers, m);
        },
      );
    },
  );
};

let tests = (
  "DrawingLaw",
  [
    Alcotest.test_case("a shifted line is measured once", `Quick, shifted),
    Alcotest.test_case(
      "folds and probe rows invalidate their own lines",
      `Quick,
      reshaped,
    ),
  ]
  @ law,
);
