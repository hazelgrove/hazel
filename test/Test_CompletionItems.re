open Alcotest;
open Haz3lcore;
open CanonicalCompletion;

/* These checks observe which work or objects were kept, in addition
   to comparing the result with an uncached whole pass. */
let parse = Test_CanonicalCompletion.must_parse;
let check_read = Test_CompletionLaw.at_sort;

let source_piece = (seg, id) => {
  let (_, _, p) = Segment.find_ctx(seg, id) |> Option.value_exn;
  p;
};

let check_current = (source, id) => {
  /* Ask for the display first, so an earlier semantic read cannot
     accidentally freshen the answer for this input. */
  let check_kept = (label, result) => {
    check(
      bool,
      label ++ " repaired the opener",
      true,
      !List.is_empty(result.shard_records),
    );
    check(
      bool,
      label ++ " kept the current piece",
      true,
      phys_equal(
        source_piece(source, id),
        source_piece(result.completed_seg, id),
      ),
    );
  };
  check_kept("decoration", for_editor(source));
  check_kept("semantic read", for_make_term(source));
  check_read(~sort=Exp, source);
};

let saved_copy = () => {
  let source = parse("module M={1;(} in 0");
  let one =
    EditingPrelude.find_tiles(
      t => List.equal(String.equal, Tile.label(t), ["1"]),
      source,
    )
    |> List.hd_exn;
  let copy = Segment.t_of_sexp(Segment.sexp_of_t(source));
  check(
    bool,
    "the reload is a separate object",
    false,
    phys_equal(source_piece(source, one.id), source_piece(copy, one.id)),
  );
  check_current(source, one.id);
  check_current(copy, one.id);
  check_current(source, one.id);
};

let retained_tail = () => {
  let source = parse("1);\n");
  let tail = List.take(List.rev(source), 2);
  check(
    bool,
    "final operand hole",
    true,
    Piece.is_grout(List.hd_exn(tail)),
  );
  check(
    bool,
    "line break before the hole",
    true,
    Piece.is_linebreak(List.last_exn(tail)),
  );
  List.iter(tail, ~f=p => check_current(source, Piece.id(p)));
};

let changed_item = () => {
  let reads = ref(0);
  let read = make_completer(~on_read=() => incr(reads), ());
  let check_one = (source, want) => {
    reads := 0;
    let whole = complete_segment_deep(~sort=Exp, source);
    let result = read(~sort=Exp, source);
    check(
      int,
      "items recomputed in " ++ Test_CanonicalCompletion.print_seg(source),
      want,
      reads^,
    );
    Test_CompletionLaw.check_result(
      ~sort=Exp,
      source,
      "counted",
      whole,
      result,
    );
  };
  let source = parse("1;2;3");
  check_one(source, 3);
  check_one(List.rev(List.rev(source)), 0);
  let change = (p: Piece.t) =>
    switch (p) {
    | Tile(t) when List.equal(String.equal, Tile.label(t), ["2"]) =>
      Piece.Tile({
        ...t,
        form: Tok("4"),
      })
    | _ => p
    };
  let changed = List.map(source, ~f=change);
  check(
    string,
    "same id with a changed digit",
    "1;4;3",
    Test_CanonicalCompletion.print_seg(changed),
  );
  check_one(changed, 1);
  /* Undo brings back the old middle piece with its own entry. */
  check_one(source, 0);
  /* This time the key (the first piece of the middle item) stays.
     The changed suffix must invalidate it in both directions. */
  let same_head = parse("1;3+2;5");
  check_one(same_head, 3);
  check_one(List.map(same_head, ~f=change), 1);
  check_one(same_head, 1);
};

/* The very same two pieces need a hole at end of file, and none at
   the beginning of 1;2. */
let changed_end = () => {
  let source = parse("1;2");
  let prefix = List.drop_last_exn(source);
  check_read(~sort=Exp, source);
  check_read(~sort=Exp, prefix);
  check_read(~sort=Exp, source);
  check(
    string,
    "a missing operand after the separator",
    "1;?",
    Test_CanonicalCompletion.print_seg(
      complete_items(~sort=Exp, prefix).completed_seg,
    ),
  );
};

/* An arm outside a case needs a wrapper only at an expression level. */
let changed_sort = () => {
  let source =
    Test_CanonicalCompletion.orphan_rules_seg("case x | _ => 1 end");
  List.iter([Sort.Rul, Exp, Rul], ~f=sort => check_read(~sort, source));
  let count = sort =>
    List.length(complete_items(~sort, source).shard_records);
  check(int, "the rule is at home", 0, count(Rul));
  check(int, "the rule needs a case", 1, count(Exp));
};

let tests = (
  "CompletionItems",
  [
    test_case("a saved module has its own intact member", `Quick, saved_copy),
    test_case(
      "a repair preserves a following break and hole",
      `Quick,
      retained_tail,
    ),
    test_case(
      "only the changed item is read, even under an old id",
      `Quick,
      changed_item,
    ),
    test_case("a separator gains and loses its operand", `Quick, changed_end),
    test_case(
      "same pieces used as rules and as an expression",
      `Quick,
      changed_sort,
    ),
  ],
);
