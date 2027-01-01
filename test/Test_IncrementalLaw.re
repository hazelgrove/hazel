open Haz3lcore;
open Test_ItemCompletionLaw;

let checked = z => {
  after_key(~root=Exp, z);
  MakeTerm.from_zip_for_sem(z, ~root=Exp);
};

/* Inserting space before the first tuple moves the second one.
   Its term stays the same object and its index must change. */
let moved_row = () => {
  let first = loaded(~root=Exp, "[(1,2),(3,4)]");
  let a = checked(first);
  let tile =
    Test_Editing.find_tiles_by_label(
      ["(", ")"],
      MakeTerm.semantic_source(first),
    )
    |> List.last_exn;
  let at =
    perform(
      ~root=Exp,
      first,
      Move(Point(Util.Point.mk(~row=0, ~col=1), None)),
    );
  let b = checked(perform(~root=Exp, at, Insert(" ")));
  let position = (p: MakeTerm.t) =>
    Id.Map.find_exn(p.term_data, tile.id).skel;
  let term = (p: MakeTerm.t) => Id.Map.find_exn(p.terms, tile.id);
  Alcotest.(check(bool))(
    "row moved",
    false,
    Poly.equal(position(a), position(b)),
  );
  Alcotest.(check(bool))("kept row", true, phys_equal(term(a), term(b)));
};

/* The very same completed parentheses may next be written.
   The child must then lose the annotation for its missing closer. */
let written = () => {
  let masks = (root, text) => {
    let z = loaded(~root, text);
    let read = z => {
      after_key(~root, z);
      MakeTerm.from_zip_for_sem_with_completion(z, ~root);
    };
    let (implied, snapshot) = read(z);
    let (explicit, _) = read(Zipper.unzip(snapshot.completed));
    require(
      "the written closer changed a shard mask",
      !Poly.equal(implied.term, explicit.term),
    );
    let (again, _) = read(z);
    check_records(require, again, implied);
  };
  /* The outer list is a complete operand. Only its grandchild's
     mask changes when the missing parenthesis is written. */
  masks(Exp, "1+[[(1]]");
  masks(Exp, "1+(2");
  masks(Exp, "(1");
  masks(Mod, "(1");
};

/* A label's children can have new ids without its printed text changing. */
let new_ids = text => {
  let z = loaded(~root=Exp, text);
  let before = checked(z);
  let replace = (p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      Piece.Tile(Tile.map_children(s => fst(Segment.IDs.replace(s)), t))
    /* Only children of the outer tiles should receive fresh ids. */
    | _ => p
    };
  let fresh =
    MakeTerm.semantic_source(z) |> List.map(~f=replace) |> Zipper.unzip;
  let after = checked(fresh);
  require(
    "equal text",
    String.equal(
      Order.print(MakeTerm.semantic_source(z)),
      Order.print(MakeTerm.semantic_source(fresh)),
    ),
  );
  require("new contents", !Poly.equal(before.term, after.term));
};

/* A saved row contributes its projectors in the order of a new parse. */
let projectors = () => {
  let z = loaded(~root=Exp, "[(1,2),(^^check(true),^^fold(3))]");
  let before = checked(z);
  let at = perform(~root=Exp, z, Move(Point(before_token(z, "1"), None)));
  let after = checked(perform(~root=Exp, at, Insert("2")));
  require(
    "both projectors survived",
    List.length(before.projector_list) == 2
    && Poly.equal(before.projector_list, after.projector_list),
  );
  require("first row changed", !Poly.equal(before.term, after.term));
};

/* A change inside a tuple cannot regroup the surrounding list. */
let same_grouping = () => {
  let z = loaded(~root=Exp, "[(1,2),(3,4)]");
  let row =
    Test_Editing.find_tiles_by_label(
      ["(", ")"],
      MakeTerm.semantic_source(z),
    )
    |> List.last_exn;
  let grouping = z => Id.Map.find_exn(checked(z).term_data, row.id).skel;
  let before = grouping(z);
  let at = perform(~root=Exp, z, Move(Point(before_token(z, "3"), None)));
  let after = perform(~root=Exp, at, Insert("2"));
  require(
    "the digit landed",
    String.equal(
      Order.print(MakeTerm.semantic_source(after)),
      "[(1,2),(23,4)]",
    ),
  );
  require(
    "the enclosing list kept its grouping",
    phys_equal(before, grouping(after)),
  );
};

/* A replacement of the same width can change precedence. */
let regroup = (text, token, expected, value) => {
  let z = loaded(~root=Exp, text);
  after_key(~root=Exp, z);
  let step = (z, action) => {
    let next = perform(~root=Exp, z, action);
    after_key(~root=Exp, next);
    next;
  };
  let result =
    List.fold(
      [
        Action.Move(Point(before_token(z, token), None)),
        Select(Resize(Local(Right, ByChar))),
        Insert("*"),
      ],
      ~init=z,
      ~f=step,
    );
  require(
    "the operator changed",
    String.equal(Order.print(MakeTerm.semantic_source(result)), expected),
  );
  Alcotest.(check(string))(
    "multiplication before addition",
    value,
    Order.value_of(result),
  );
};

let many = n => {
  open QCheck.Gen;
  let* count = int_range(3, n);
  let* i = oneof_list([0, count / 2, count - 1]);
  let* input = oneof_list(["x", "(", "=", "\n", "#c#", "2"]);
  let+ shape = oneof_list(["members", "table", "case", "local"]);
  let text = MemberWork.program(shape, count + 2);
  (text, MemberWork.name(i), input);
};

/* Every prefix in a row, a case arm, a local binding or a member agrees
   with the whole reader, including deletion on either side of the caret. */
let inside = ((text, target, input)) => {
  let z = loaded(~root=Exp, text);
  let source = MakeTerm.semantic_source(z);
  let point = before_token(z, target);
  let insert =
    Language.Token.to_list(input) |> List.map(~f=k => Action.Insert(k));
  let edits =
    insert
    @ [Destruct(Local(Left, ByChar)), Destruct(Local(Right, ByChar))];
  after_key(~root=Exp, z);
  let z = perform(~root=Exp, z, Move(Point(point, None)));
  after_key(~root=Exp, z);
  require(
    "moved before the selected name",
    String.is_prefix(
      String.drop_prefix(Order.print(source), Order.offset(z)),
      ~prefix=target,
    ),
  );
  let step = (before, a) => {
    let z = perform(~root=Exp, before, a);
    after_key(~root=Exp, z);
    /* Typing the closing # of a comment can step over an
       existing closer. Every key must change the source or move. */
    require(
      "ineffective " ++ Action.show(a),
      Order.offset(before) != Order.offset(z)
      || !
           Poly.equal(
             MakeTerm.semantic_source(before),
             MakeTerm.semantic_source(z),
           ),
    );
    z;
  };
  let last = List.fold(edits, ~init=z, ~f=step);
  require(
    "the row edit changed the program",
    !Poly.equal(MakeTerm.semantic_source(last), source),
  );
  true;
};

let cases = n =>
  QCheck.make(many(n), ~print=((text, target, input)) =>
    Printf.sprintf("type %S before %s in %S", input, target, text)
  );

/* In a type, a literal can name a path only as an argument. */
let argument = () => {
  let before = loaded(~root=Exp, "type T=(1) in 0");
  let at =
    perform(
      ~root=Exp,
      before,
      Move(Point(Util.Point.mk(~row=0, ~col=7), None)),
    );
  after_key(~root=Exp, at);
  let apply = perform(~root=Exp, at, Insert("F"));
  require(
    "inserted the type function",
    String.equal(
      Order.print(MakeTerm.semantic_source(apply)),
      "type T=F(1) in 0",
    ),
  );
  after_key(~root=Exp, apply);
  let back = perform(~root=Exp, apply, Destruct(Local(Left, ByChar)));
  after_key(~root=Exp, back);
};

/* Reusing the first member must replay all of its term data. */
let adopted = () =>
  List.iter(
    Order.inline_collections,
    ~f=((root, text, edits)) => {
      let z = loaded(~root, text);
      same_parse(~root, z);
      let next = List.fold(edits, ~init=z, ~f=perform(~root));
      require(
        "edited the final use in " ++ text,
        String.equal(
          Order.print(MakeTerm.semantic_source(next)),
          text ++ "2",
        ),
      );
      same_parse(~root, next);
    },
  );

let tests = (
  "IncrementalLaw",
  [
    Alcotest.test_case("adopted ids in a reused member", `Quick, adopted),
    Alcotest.test_case(
      "a moved tuple keeps its term and takes its new position",
      `Quick,
      moved_row,
    ),
    Alcotest.test_case(
      "a written bracket loses the missing shard mask",
      `Quick,
      written,
    ),
    /* A space has its own id. Without it only tile ids change. */
    Alcotest.test_case(
      "new ids inside an unchanged label",
      `Quick,
      () => {
        new_ids("1+(x=2, y=3)");
        new_ids("1+(x=2,y=3)");
      },
    ),
    Alcotest.test_case(
      "projectors in an unchanged row stay in order",
      `Quick,
      projectors,
    ),
    Alcotest.test_case(
      "an edit in a row keeps the list grouping",
      `Quick,
      same_grouping,
    ),
    Alcotest.test_case(
      "changing a single operator regroups the program",
      `Quick,
      () => {
        /* Only the second replacement must change the grouping. */
        regroup("2+3+4", "+", "2*3+4", "10");
        regroup("2+3-4", "-", "2+3*4", "14");
      },
    ),
    Alcotest.test_case(
      "making a literal a type argument changes its reading",
      `Quick,
      argument,
    ),
    /* Both plus signs belong to the sum, including when an edit
       outside the braces leaves just the saved reading of its type. */
    Alcotest.test_case(
      "a saved sum keeps the positions of both plus signs",
      `Quick,
      () => {
        ignore(inside(("module M={type T = + A + B} in z", "z", "x")));
        ignore(inside(("z:{type T = + A + B}", "z", "x")));
      },
    ),
    /* A constructor with a base type's name can own a tuple payload.
       Reusing the sum must restore the final terms of all its slots. */
    Alcotest.test_case(
      "a saved constructor keeps its payload and folded slot",
      `Quick,
      () => {
        ignore(inside(("z:{type T = + Bool(Int,Int)}", "z", "x")));
        ignore(
          inside(("module M={type T = + Int(_, ^^fold(_))} in z", "z", "x")),
        );
      },
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=80,
      ~slow_cases=cases(16),
      "every key in a definition agrees with reading it from scratch",
      cases(3),
      inside,
    ),
);
