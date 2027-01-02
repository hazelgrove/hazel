open Haz3lcore;
open Test_ItemCompletionLaw;

let checked = z => {
  after_key(~root=Exp, z);
  MakeTerm.from_zip_for_sem(z, ~root=Exp);
};

/* An inner delimiter takes the enclosing term's extent, keeping
   its own sort and piece. Both readers share this map update. */
let adopted = (text, label, sort) => {
  let z = loaded(~root=Exp, text);
  let data = checked(z).term_data;
  let source = MakeTerm.semantic_source(z);
  let piece = Test_Editing.find_tiles_by_label(label, source) |> List.hd_exn;
  let id = piece.id;
  require("inner sort", Poly.equal(TermData.sort(id, data), sort));
  require(
    "inner tile",
    Poly.equal(TermData.root_tile(id, data), Some(piece)),
  );
  require(
    "outer extent",
    Poly.equal(TermData.segment(id, data), Some(source)),
  );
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

/* Editing the body of a let keeps the expression between = and in. */
let definition = () => {
  let z = loaded(~root=Exp, "let x=1+2 in 3");
  let plus =
    Test_Editing.find_tiles_by_label(["+"], MakeTerm.semantic_source(z))
    |> List.hd_exn;
  let before = checked(z);
  let at = perform(~root=Exp, z, Move(Point(before_token(z, "3"), None)));
  let after = checked(perform(~root=Exp, at, Insert("2")));
  let rhs = (p: MakeTerm.t) => Id.Map.find_exn(p.terms, plus.id);
  require("the body changed", !Poly.equal(before.term, after.term));
  require(
    "the definition was reused",
    phys_equal(rhs(before), rhs(after)),
  );
};

/* Extending the function name keeps the spaces around a deferred argument. */
let deferred = text => {
  let z = loaded(~root=Exp, text);
  let written = z => MakeTerm.go(MakeTerm.semantic_source(z));
  ignore(checked(z));
  ignore(written(z));
  let at = perform(~root=Exp, z, Move(Point(before_token(z, "f"), None)));
  let edited = perform(~root=Exp, at, Insert("g"));
  /* Exercise layout reuse before the semantic read, which omits it. */
  let after = written(edited);
  ignore(checked(edited));
  let printed =
    Test_ExpToSegment.exp_to_segment_roundtrip(after.term) |> Order.print;
  Alcotest.(check(string))("argument spacing", "g" ++ text, printed);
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

/* A second pass over the same empty parentheses must supply its own hole.
   A pass over the result must keep the hole it was given. */
let grout_ids = () => {
  let empty = [Piece.mk_tile(Form.parens_form(Exp), [[]])];
  let fill = Segment.regrout(Nib.Shape.(concave(), concave()));
  let id = seg =>
    switch (Segment.holes(seg)) {
    | [g] => Grout.id(g)
    | _ => Alcotest.fail("one hole between the parentheses")
    };
  let first = fill(empty);
  require(
    "a new hole gets a new id",
    !Id.equal(id(first), id(fill(empty))),
  );
  require(
    "the old hole keeps its id",
    Id.equal(id(first), id(fill(first))),
  );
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

/* Displaying another result cannot make the source lose its grouping. */
let after_result = (text, expected) => {
  let z = loaded(~root=Exp, text);
  let at = perform(~root=Exp, z, Move(Point(before_token(z, "3"), None)));
  let syntax = CachedSyntax.init(at);
  let one =
    Test_HighlightProjector.tile_id("1", syntax.segment) |> Option.value_exn;
  let grouping = (s: CachedSyntax.t) =>
    Id.Map.find_exn(s.term_data, one).skel;
  let next = perform(~root=Exp, ~syntax, at, Insert("2"));
  display_result();
  let s =
    CachedSyntax.calculate(
      ~show_implicit_quantifiers=false,
      next,
      Id.Map.empty,
      Id.Map.empty,
      CachedSyntax.mark_old(syntax),
    );
  require(
    "the digit landed",
    String.equal(Order.print(s.segment), expected),
  );
  ignore(check_display(~check=require, s, Zipper.unselect_and_zip(next)));
  require(
    "the source kept its grouping across a result in " ++ text,
    phys_equal(grouping(syntax), grouping(s)),
  );
};

/* A new digit changes the operand, but cannot regroup its siblings. */
let same_grouping = (~interleave=false, text, witness, expected) => {
  let z = loaded(~root=Exp, text);
  let row =
    Test_Editing.find_tiles_by_label(witness, MakeTerm.semantic_source(z))
    |> List.last_exn;
  let grouping = z => Id.Map.find_exn(checked(z).term_data, row.id).skel;
  let before = grouping(z);
  let at = perform(~root=Exp, z, Move(Point(before_token(z, "3"), None)));
  /* Setting up another empty editor reads a single hole. */
  if (interleave) {
    ignore(MakeTerm.go(Zipper.zip(Zipper.init())));
  };
  let after = perform(~root=Exp, at, Insert("2"));
  require(
    "the digit landed",
    String.equal(Order.print(MakeTerm.semantic_source(after)), expected),
  );
  require(
    "the unchanged level kept its grouping in " ++ text,
    phys_equal(before, grouping(after)),
  );
};

/* During reassembly a shard with its parent's id belongs to the
   parent. The very same list can first have been read on its own. */
let beside_parent = () => {
  let z = loaded(~root=Exp, "(x)");
  let z = perform(~root=Exp, z, Move(Point(before_token(z, "x"), None)));
  let rs = z.relatives;
  let (parent, outer) = List.hd_exn(rs.ancestors);
  let child =
    Test_Editing.find_tiles_by_label(["x"], Siblings.zip(rs.siblings))
    |> List.hd_exn;
  ignore(Relatives.reassemble(rs));
  /* Supply the parent's id as a shard match would, without copying
     either side of the caret. */
  let changed = {
    ...rs,
    ancestors: [
      (
        {
          ...parent,
          id: child.id,
        },
        outer,
      ),
    ],
  };
  let read = () => Relatives.reassemble(changed);
  let whole = TypingWork.from_scratch(read);
  require("the parent took a shard", !Poly.equal(whole, changed));
  require("reassembled under the new parent", Poly.equal(whole, read()));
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
  let* after = bool;
  let typed = {
    let+ key = oneof_list(["x", "(", "=", "\n", " ", "#c#", "2"]);
    Language.Token.to_list(key) |> List.map(~f=k => Action.Insert(k));
  };
  let pasted = {
    let* n = int_range(10, 9999);
    let+ name = bool;
    [Action.Paste(name ? MemberWork.name(n) : Int.to_string(n))];
  };
  let* input = oneof_weighted([(3, typed), (1, pasted)]);
  let+ shape = oneof_list(["members", "bare", "table", "case", "local"]);
  let rows = (separator, row) =>
    List.init(count, ~f=i => row(Int.to_string(i), MemberWork.name(i)))
    |> String.concat(~sep=separator);
  let text =
    switch (shape) {
    | "case" =>
      "case x\n"
      ++ rows("\n", (n, v) => "| " ++ n ++ " => (" ++ v ++ ", x)")
      ++ "\nend"
    | "local" =>
      "let f=fun x ->\n"
      ++ rows("\n", (n, v) => "let y" ++ n ++ "=(" ++ v ++ ",x) in")
      ++ "\ny0 in f(2)"
    | "bare" => MemberWork.program(~brackets=false, "members", count + 2)
    | _ => MemberWork.program(shape, count + 2)
    };
  (Sort.Exp, text, MemberWork.name(i), after, input);
};

/* The same numbers as the typing benchmark, including the bare
   operands that share a level with their surrounding definitions. */
let number = n => {
  open QCheck.Gen;
  let* size = int_range(3, n);
  let* shape = oneof_list(["chain", "module", "table", "case", "locals"]);
  let* brackets = bool;
  let* after = bool;
  let+ digit = int_range(0, 9);
  let (target, text) =
    EditorWork.drawing_program(~brackets, shape, size + 2);
  (Sort.Exp, text, target, after, [Action.Insert(Int.to_string(digit))]);
};

let definitions = n =>
  QCheck.Gen.oneof_weighted([(4, many(n)), (1, number(n))]);

/* A new opener can make every following member wait for an “in”.
   Mix expressions, declarations and nested members on either side
   of explicit and implicit separators. */
let in_member = {
  open QCheck.Gen;
  let* (_, root) = roots;
  let* sep = oneof_list([";", ";\n", "\n"]);
  let* typed = oneof_weighted([(1, return(true)), (3, return(false))]);
  let* member = oneof_list(Test_ModulePrinting.module_members);
  let* decl = oneof_list(Test_ModulePrinting.signature_items);
  let* complete = bool;
  let* cut = int_range(1, String.length(member));
  let member = complete ? member : String.prefix(member, cut);
  let+ body = oneof_list(["(2 * 3)", "((2))", "(let z=1 in z)"]);
  let (target, fragment, items) =
    Sort.equal(root, Sig)
      ? (
        "Focus",
        " -> (Int)",
        ["let a : (Focus)", "let b : Int", decl, "type T = Int"],
      )
      : (
        "focus",
        " + " ++ body,
        ["let a = (focus)", "let b = 1", member, "let c = 2"],
      );
  let text = String.concat(~sep, items);
  let text =
    Sort.equal(root, Exp) ? "module M = {" ++ text ++ "} in 0" : text;
  let actions =
    typed
      ? Language.Token.to_list(fragment)
        |> List.map(~f=k => Action.Insert(k))
      : [Action.Paste(fragment)];
  (root, text, target, true, actions);
};

/* Every typed prefix or paste in a row, case arm, binding or member agrees
   with the whole reader, including deletion on either side of the caret. */
let inside = ((root, text, target, after, input)) => {
  let z = loaded(~root, text);
  let source = MakeTerm.semantic_source(z);
  let point = before_token(z, target);
  let skip = after ? String.length(target) : 0;
  let point = {
    ...point,
    col: point.col + skip,
  };
  let edits =
    input
    @ [
      Action.Destruct(Local(Left, ByChar)),
      Destruct(Local(Right, ByChar)),
    ];
  after_key(~root, z);
  let z = perform(~root, z, Move(Point(point, None)));
  after_key(~root, z);
  require(
    "moved to the intended side of the selected token",
    Order.offset(z) >= skip
    && String.is_prefix(
         String.drop_prefix(Order.print(source), Order.offset(z) - skip),
         ~prefix=target,
       ),
  );
  let step = (before, a) => {
    let z = perform(~root, before, a);
    after_key(~root, z);
    switch (a) {
    | Paste(fragment) when after =>
      require(
        "the paste reached the chosen name",
        String.is_substring(
          Order.print(MakeTerm.semantic_source(z)),
          ~substring=target ++ fragment,
        ),
      )
    | _ => ()
    };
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

let cases = draw =>
  QCheck.make(draw, ~print=((root, text, target, after, input)) =>
    Printf.sprintf(
      "%s: %s %s %s in %S",
      Sort.show(root),
      Test_RoundtripFuzz.show_actions(input),
      after ? "after" : "before",
      target,
      text,
    )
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

/* An editable annotation may still contain an open signature. The next
   key sees the source program, even when the value looks like a result. */
let edit_ascription = text => {
  let before = loaded(~root=Exp, text);
  let step = () =>
    Test_Editing.perform(
      ~settings=Language.CoreSettings.on,
      before,
      [Insert("=")],
    );
  let after = step();
  let whole = TypingWork.from_scratch(step);
  require(
    "same_editor after a signature",
    same_editor(~before, after, whole),
  );
  require(
    "typed = after a signature",
    String.equal(Order.print(MakeTerm.semantic_source(after)), text ++ "="),
  );
  after_key(~root=Exp, after);
};

let tests = (
  "IncrementalLaw",
  [
    Alcotest.test_case(
      "a moved tuple keeps its term and takes its new position",
      `Quick,
      moved_row,
    ),
    Alcotest.test_case(
      "an edited body keeps its let definition",
      `Quick,
      definition,
    ),
    Alcotest.test_case(
      "a kept argument still lends its whitespace to the call", `Quick, () =>
      List.iter(["f( _)", "f(a = _)", "f(1, _ )"], ~f=deferred)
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
      "an absorbed delimiter spans the whole form",
      `Quick,
      () => {
        adopted("[1,2]", [","], Exp);
        adopted("{let x=1;let y=2}", [";"], Mod);
        adopted("case 1 | _ => 2 end", ["|", "=>"], Rul);
      },
    ),
    Alcotest.test_case("a sibling gets a new parent", `Quick, beside_parent),
    Alcotest.test_case("only a new hole takes a new id", `Quick, grout_ids),
    Alcotest.test_case(
      "projectors in an unchanged row stay in order",
      `Quick,
      projectors,
    ),
    Alcotest.test_case(
      "reading the result between keys keeps the source grouping",
      `Quick,
      () => {
        after_result("[1,3]", "[1,23]");
        after_result(
          "module M = {let a=1;let b=3} in 0",
          "module M = {let a=1;let b=23} in 0",
        );
      },
    ),
    Alcotest.test_case(
      "an edit in a row keeps the surrounding grouping",
      `Quick,
      () => {
        same_grouping("[(1,2),(3,4)]", ["(", ")"], "[(1,2),(23,4)]");
        same_grouping("[1,3]", ["1"], "[1,23]");
        same_grouping(
          ~interleave=true,
          "module M = {let a=1;let b=3} in 0",
          ["1"],
          "module M = {let a=1;let b=23} in 0",
        );
      },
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
    Alcotest.test_case(
      "editing source after a signature or a projection from one", `Quick, () =>
      List.iter(["{}:{}", ":{}.x", "let s:{}={} in s"], ~f=edit_ascription)
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      ~slow_cases=cases(definitions(16)),
      "every key in a definition agrees with reading it from scratch",
      cases(definitions(3)),
      inside,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "pasting or typing brackets inside a member agrees with the whole reader",
      cases(in_member),
      inside,
    ),
);
