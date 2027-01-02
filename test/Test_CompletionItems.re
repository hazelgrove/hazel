open Alcotest;
open Haz3lcore;
open CanonicalCompletion;

/* These checks observe which work or objects were kept, in addition
   to comparing the result with an uncached whole pass. */
let parse = Test_CanonicalCompletion.must_parse;
let check_read = Test_ItemCompletionLaw.at_sort;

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
  let one = Test_Editing.find_tiles_by_label(["1"], source) |> List.hd_exn;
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

/* A new list of the same pieces must not turn their parent into a
   change for the chip projector. A paste can rebuild many such lists. */
let rebuilt_child = () => {
  let source = parse("(0)");
  let copy =
    switch (source) {
    | [Tile(t)] =>
      let fresh = Tile.map_children(List.map(~f=Fn.id), t);
      check(bool, "new child list", false, phys_equal(fresh, t));
      [Piece.Tile(fresh)];
    | _ => fail("expected a parenthesis")
    };
  let read = make_completer();
  List.iter(
    [source, copy, source],
    ~f=seg => {
      check_read(~sort=Exp, seg);
      let result = read(~sort=Exp, seg);
      check(
        bool,
        "keep this parent",
        true,
        phys_equal(seg, result.completed_seg),
      );
    },
  );
};

/* A written tile bounds a chip only when all repairs lie inside it. */
let separate_repairs = () => {
  let source = parse("module A={1;(} in 0; module B={2;(} in 3");
  check(
    int,
    "both members need a chip",
    2,
    List.length(for_query(source).insertions),
  );
  check_read(~sort=Exp, source);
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

let observed = (~sort) => {
  let reads = ref([]);
  let read = make_completer(~on_read=item => reads := [item, ...reads^], ());
  source => {
    reads := [];
    let whole = Test_ItemCompletionLaw.whole_read(~sort, source);
    let result = read(~sort, source);
    Test_ItemCompletionLaw.check_result(
      ~sort,
      source,
      "counted",
      whole,
      result,
    );
    reads^;
  };
};

let counted = (~sort) => {
  let read = observed(~sort);
  source => List.length(read(source));
};

let changed_item = () => {
  let read = counted(~sort=Exp);
  let check_one = (source, want) =>
    check(
      int,
      "items recomputed in " ++ Test_CanonicalCompletion.print_seg(source),
      want,
      read(source),
    );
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
    /* Change just 2 to 4 so the other items retain their identity. */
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

/* Adding a sibling costs work on the first reading, but no work on
   the next key in the original member, even with rebuilt parents. */
let edit_cost = (~root, text, token, sibling) => {
  open Test_ItemCompletionLaw;
  let run = text => {
    let initial = loaded(~root, text);
    let point = before_token(initial, token);
    let at = perform(~root, initial, Move(Point(point, None)));
    let read = counted(~sort=root);
    let first = read(MakeTerm.semantic_source(at));
    let changed =
      perform(~root, at, Insert("x")) |> MakeTerm.semantic_source;
    check(
      string,
      "the key reached the member",
      String.substr_replace_first(text, ~pattern=token, ~with_="x" ++ token),
      Test_TypingOrder.print(changed),
    );
    (first, read(changed));
  };
  let (cold, next) =
    run(String.substr_replace_first(text, ~pattern=sibling, ~with_=""));
  let (longer, again) = run(text);
  check(bool, "the new sibling was read", true, longer > cold);
  check(bool, "the edit needed new work", true, next > 0);
  check(int, "the sibling added no work in " ++ text, next, again);
};

let siblings = () => {
  edit_cost(
    ~root=Exp,
    "module M = {\n  let a = (1);\n  let b = (2)\n} in M.a",
    "1",
    ";\n  let b = (2)",
  );
  edit_cost(
    ~root=Exp,
    "let a = (1) in\n  let b = (2) in\n  a",
    "1",
    "\n  let b = (2) in",
  );
  edit_cost(
    ~root=Sig,
    "module M : {\n  let a : Int;\n  let b : Int\n}",
    "a",
    ";\n  let b : Int",
  );
  edit_cost(~root=Mod, "let a={1;2}", "1", ";2");
  edit_cost(~root=Mod, "let a={1; 2;\n 3; 4}", "1", "; 2;\n 3; 4");
  edit_cost(~root=Exp, "module M={let a=1;let b=2} in M.a", "a", ";let b=2");
  edit_cost(
    ~root=Sig,
    "module M : {let a : Int;let b : Int}",
    "a",
    ";let b : Int",
  );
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

/* Inserting the missing = also supplies an operand with its own id. */
let reserved_hole = () => {
  let source = parse("let x in 2");
  let binder =
    Test_Editing.find_tiles_by_label(["let", "=", "in"], source)
    |> List.hd_exn;
  let occupied =
    Zipper.MapPiece.of_segment(
      fun
      | Tile(t) when Tile.has_label(t, ["2"]) => [
          Tile({
            ...t,
            id: Id.next(binder.id),
          }),
        ]
      /* Only the 2 takes the id reserved for the missing operand. */
      | p => [p],
      source,
    );
  check_read(~sort=Exp, occupied);
};

/* A case synthesized in one item must give way if another item
   acquires its id, even when the entire first item is reused. */
let reserved_case = () => {
  let rules =
    Test_CanonicalCompletion.orphan_rules_seg("case x | _ => 1 end");
  switch (parse("(1);2")) {
  | [Tile(group), semi, Tile(two)] =>
    let first =
      Piece.Tile({
        ...group,
        children: [rules],
      });
    let source = last => [first, semi, Piece.Tile(last)];
    let count = counted(~sort=Exp);
    let repeated = source(two);
    ignore(count(repeated));
    check(
      int,
      "only the wrapper and its item need reading again",
      2,
      count(repeated),
    );
    let initial = complete_items(~sort=Exp, source(two));
    let wrapper = List.hd_exn(initial.shard_records).tile_id;
    let changed =
      source({
        ...two,
        id: wrapper,
      });
    check_read(~sort=Exp, changed);
    check_read(~sort=Exp, source(two));
  | _ => fail("expected two items")
  };
};

/* A parsed suggestion in a module or signature changes the display
   without changing the input to the semantic read. Check both. */
let suggested = () =>
  List.iter(
    [Sort.Mod, Sig],
    ~f=root => {
      let z =
        Test_ItemCompletionLaw.perform(
          ~root,
          Zipper.init(),
          Buffer(Set(LLM(")"))),
        );
      let text = Test_TypingOrder.print;
      check(
        string,
        "the suggestion is visible",
        ")",
        text(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
      check(
        string,
        "it was not accepted",
        "",
        text(MakeTerm.semantic_source(z)),
      );
      Test_ItemCompletionLaw.after_key(~root, z);
    },
  );

module Boundaries = Test_CompletionBoundaries;

/* A broken member may require completing its level together. Its
   unaffected siblings must still consist of their own pieces. */
let beside = text =>
  test_case(
    Boundaries.name(text),
    `Quick,
    () => {
      let source = parse(text);
      let completed = for_make_term(source).completed_seg;
      List.iter(
        ["1", "4"],
        ~f=token => {
          let tile =
            Test_Editing.find_tiles_by_label([token], source) |> List.hd_exn;
          check(
            bool,
            "kept " ++ token,
            true,
            phys_equal(
              source_piece(source, tile.id),
              source_piece(completed, tile.id),
            ),
          );
        },
      );
      check_read(~sort=Exp, source);
    },
  );

let left_open = (shape, n) => {
  let marked =
    switch (shape) {
    | "members" =>
      MemberWork.program(shape, n + 2)
      |> String.substr_replace_first(
           ~pattern="} in M.x0",
           ~with_="§} in§ M.x0",
         )
    | "case" =>
      MemberWork.program(shape, n + 2)
      |> String.substr_replace_first(~pattern="\nend", ~with_="\n§end§")
    | _ => "(" ++ MemberWork.program("local", n + 2) ++ "§)§"
    };
  let (_, z, _) = Boundaries.erase(~root=Exp, marked);
  z;
};

/* When a missing closer can reach all the way to the end, complete
   the level once. Its children may have their own items. */
let open_form = (shape, n) => {
  let read = observed(~sort=Exp);
  let once = z => {
    let source = MakeTerm.semantic_source(z);
    let misses = read(source);
    check(
      int,
      "read the whole level once",
      1,
      List.count(misses, ~f=Segment.ptr_eq(source)),
    );
    List.length(misses);
  };
  let z = left_open(shape, n);
  let cold = once(z);
  let key = (z, i) => {
    let token = MemberWork.name(i);
    let point = Test_ItemCompletionLaw.before_token(z, token);
    let at = Boundaries.move(~root=Exp, z, point);
    let next = Boundaries.press(~root=Exp, at, Insert("x"));
    let text = z => Test_TypingOrder.print(MakeTerm.semantic_source(z));
    check(
      string,
      "the name changed",
      String.substr_replace_first(
        text(z),
        ~pattern=token,
        ~with_="x" ++ token,
      ),
      text(next),
    );
    check(bool, "no more reads than from scratch", true, once(next) <= cold);
    next;
  };
  ignore(List.fold([0, n / 2, n - 1], ~init=z, ~f=key));
};

let one_level = shape =>
  test_case("a key inside " ++ shape ++ " with a missing closer", `Slow, () =>
    List.iter([3, 30, 200], ~f=open_form(shape))
  );

/* Check completion after every key on the work samples. Keep the
   comparison of terms under every id on the smaller inputs above.
   On a long chain of lets each term contains the rest of the chain. */
let thousand = (root, shape, row, keys) =>
  test_case(
    "type "
    ++ keys
    ++ " at row "
    ++ Int.to_string(row)
    ++ " in 1,000 lines of "
    ++ shape
    ++ " at "
    ++ Sort.show(root),
    `Slow,
    () => {
      let (_, program) =
        EditorWork.drawing_program(~brackets=false, shape, 1000);
      let text =
        Sort.equal(root, Mod)
          ? String.chop_suffix_exn(program, ~suffix=" in 0") ++ "; M"
          : program;
      let z = AtOnce.zipper_at(~root, text);
      let pattern = "\n  let x" ++ Int.to_string(row) ++ " ";
      let idx = Option.value_exn(String.substr_index(text, ~pattern));
      let point = Test_TabDispatch.point_after(String.prefix(text, idx));
      let observe = Test_ItemCompletionLaw.completion_after_key;
      let at = Boundaries.move(~observe, ~root, z, point);
      let insert = "\n" ++ keys;
      let next =
        List.fold(
          Test_Editing.string_to_ltr_actions(insert),
          ~init=at,
          ~f=Boundaries.press(~observe, ~root),
        );
      check(
        string,
        "the edit landed",
        String.substr_replace_first(
          text,
          ~pattern,
          ~with_="\n  " ++ keys ++ pattern,
        ),
        Test_TypingOrder.print(MakeTerm.semantic_source(next)),
      );
    },
  );

let slot = (tail, keys) =>
  Boundaries.edited(
    ~what="insert " ++ keys ++ " in ",
    Exp,
    "let a = 1 in\n¦let b = 2 in\n" ++ tail,
    Test_Editing.string_to_ltr_actions(keys ++ "\n"),
  );

let at_boundaries =
  [
    beside(
      "module M = {\n  let x = 1;\n  let y = (2 + 3;\n  let z = 4\n} in\nM.x",
    ),
    beside("module M = {\n  let x = 1;\n  let y\n  let z = 4\n} in\nM.x"),
    beside(
      "module M = {\n  let x = 1\n    let y = 2;\n  let z = 4\n} in\nM.x",
    ),
    beside(
      "module A = {\n  let a = 1;\n  module B = {\n    let b = (1 +;\n    let c = 2\n  };\n  let d = 4\n} in\nA.a",
    ),
    beside("module M = {\n  let x = 1;\n  let y = 2\nlet z = 4 in\nM.x"),
    Boundaries.deleted(
      Mod,
      "module M = {\n  let x = 1;\n  let a = 1 in\n  let b = (2 + 3§)§ in\n  a + b;\n  let z = 4\n};\nM.x",
      "module M = { let x = 1; let a = 1 in let b = (2 + 3) in a + b; let z = 4 }; M.x",
    ),
    Boundaries.deleted(
      Mod,
      "module M = {\n  let x = 1;\n  let a = 1 in\n  let b = 2 in\n  (a + b§)§;\n  let z = 4\n};\nM.x",
      "module M = { let x = 1; let a = 1 in let b = 2 in (a + b); let z = 4 }; M.x",
    ),
    Boundaries.edited(
      Exp,
      "let f = fun x ->\ncase x\n| 1 => 2\n| _ => 3\nend in\n¦f(0)",
      Test_Editing.string_to_ltr_actions("let z = 0\n"),
    ),
    one_level("members"),
    one_level("case"),
    one_level("bracket"),
    thousand(Exp, "chain", 333, "case x"),
    thousand(Exp, "module", 500, "let q = (1 + 2"),
    thousand(Mod, "module", 500, "let q = (1 + 2"),
  ]
  @ List.concat_map(["b + 1 :: [b]", "zz"], ~f=tail =>
      List.map(["let", "let foo", "type t ="], ~f=slot(tail))
    );

/* A different indent before exactly the same body moves let y from
   its outer to its inner module. Undo must put it back. */
let moved_body = () => {
  let (_, z, _) =
    Boundaries.erase(
      ~root=Exp,
      "let a=1 in\n  {module N={let x=1§}§;\n    let y=2}",
    );
  let before = MakeTerm.semantic_source(z);
  let (head, body) =
    List.split_while(before, ~f=p => !Piece.is_linebreak(p));
  let (lb, rest) = (List.hd_exn(body), List.tl_exn(body));
  let after = head @ [lb, ...List.drop_while(rest, ~f=Piece.is_space)];
  let read = source => {
    check_read(~sort=Exp, source);
    let actual = complete_items(~sort=Exp, source);
    Test_CanonicalCompletion.print_seg(actual.completed_seg)
    |> String.filter(~f=c => !Char.is_whitespace(c));
  };
  let sibling = "leta=1in{moduleN={letx=1};lety=2}";
  check(string, "aligned", sibling, read(before));
  check(string, "deeper", "leta=1in{moduleN={letx=1;lety=2}}", read(after));
  check(string, "undo", sibling, read(before));
};

let tests = (
  "CompletionItems",
  [
    test_case(
      "a second repair outside the first tile",
      `Quick,
      separate_repairs,
    ),
    test_case(
      "a sibling takes the id of a supplied case",
      `Quick,
      reserved_case,
    ),
    test_case("a sibling owns the proposed hole id", `Quick, reserved_hole),
    test_case("two previews at a non-expression root", `Quick, suggested),
    test_case("a saved module has its own intact member", `Quick, saved_copy),
    test_case("same pieces in a new child list", `Quick, rebuilt_child),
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
    test_case("a shared body at a new indentation", `Quick, moved_body),
    test_case("a key leaves other members alone", `Quick, siblings),
    test_case("a separator gains and loses its operand", `Quick, changed_end),
    test_case(
      "same pieces used as rules and as an expression",
      `Quick,
      changed_sort,
    ),
  ]
  @ at_boundaries,
);
