open Language;
open Alcotest;
open Test_Statics_Prelude;
open FTemp;
open Typ;
module ShapeMessages = {
  /* The message on the one tuple in `program`. */
  let tuple_message = (name, program, expected) =>
    test_case(
      name,
      `Quick,
      () => {
        let map = statics(parse_exp(program));
        let tuple =
          info_where(
            map,
            fun
            | Tuple(_) => true
            | _ => false,
          );
        check(
          Alcotest.string,
          "message",
          expected,
          Haz3lcore.ErrorPrint.string_of_marks(InfoExp(tuple), tuple.marks),
        );
      },
    );

  let tests = [
    tuple_message(
      "A tuple with too few elements says how many it has",
      "(1, 2) : (Int, Int, Int)",
      "Expecting a tuple of 3 elements but got 2 elements",
    ),
    tuple_message(
      "A tuple with a wrong label says which labels are missing",
      "(a=1, c=2) : (a=Int, b=Int)",
      "Missing label b; expecting labels a, b",
    ),
    tuple_message(
      "A tuple is not told a label is missing when the type has a label hole",
      "(a=1, c=2, d=3) : (?=?, b=Int)",
      "Expecting a tuple of 2 elements but got 3 elements",
    ),
    tuple_message(
      "A tuple with a label hole is not told a label is missing",
      "(?=1, c=2, d=3) : (a=Int, b=Int)",
      "Expecting a tuple of 2 elements but got 3 elements",
    ),
    tuple_message(
      "A tuple with no labels is not told the labels it is missing",
      {|("a", 1, true) : (name=String, age=Int)|},
      "Expecting a tuple of 2 elements but got 3 elements",
    ),
    tuple_message(
      "A label that is not an identifier is quoted",
      {|(name="red", age=1) : (`favorite color`=String, age=Int)|},
      "Missing label `favorite color`; expecting labels `favorite color`, age",
    ),
    tuple_message(
      "A tuple against the empty tuple has a type mismatch, not a shape",
      "(1, 2) : ()",
      "Expecting type () but got inconsistent type (Int, Int)",
    ),
    tuple_message(
      "A recursive tuple type is unrolled to count its elements",
      "type T = (Int, [T]) in (1, [], 3) : T",
      "Expecting a tuple of 2 elements but got 3 elements",
    ),
  ];
};

/* An unannotated tuple pattern takes its labels from the definition, as
   it does from a variable's type (7h3kk1d, #2049) */
/* An open entry of the analyzed type (an unknown one, or one with an
   unknown label) may take a label the type lacks; an explicitly unlabeled
   one may not (2782/F38) */
module LetPatternLabels = {
  let marks = (name, src, expected) =>
    test_case(name, `Quick, () =>
      check(
        Alcotest.list(Alcotest.string),
        "messages",
        expected,
        messages(statics(parse_exp(src))),
      )
    );
  let no_marks = (name, src) => marks(name, src, []);

  let tests = [
    no_marks(
      "A module literal can be the value of one field",
      "let p : (a = { let x : Int }) = { let x = 2 } in p",
    ),
    no_marks(
      "A branch can supply a module to a field",
      "let f = fun (p : (a = { let x : Int })) -> p.a in f(if true then { let x = 2 } else { let x = 3 })",
    ),
    marks(
      "A module is not a labeled tuple in the value of a field",
      "let v = (n={ let a = 1 }) in let x : (m={ let a : Int }) = v in x",
      ["Missing label m; expecting label m"],
    ),
    marks(
      "A field checked against a signature checks its value",
      {|let x : { let a : Int } = (n={ let a = "wrong" }) in x|},
      [
        "Expecting type Int but got inconsistent type String",
        "Unexpected label n; no labels were expected",
      ],
    ),
    /* Each level analyzes the value twice, to see whether it has the label
       and as the entry's value, so the work may double with the depth but not
       more. It is counted in nodes built. */
    test_case(
      "Nested lifts at most double the work at each level",
      `Quick,
      () => {
        let work = depth => {
          let program =
            List.fold(List.range(1, depth + 1), ~init="1", ~f=(value, _) =>
              "(let x : (a=Int) = if true then " ++ value ++ " else 2 in x.a)"
            )
            |> parse_exp;
          let before = IdTagged.built^;
          let _ = statics(program);
          Float.of_int(IdTagged.built^ - before);
        };
        check(
          Alcotest.bool,
          "work at depth 7 is under 2.3 times that at 6",
          true,
          Float.(work(7) < 2.3 * work(6)),
        );
      },
    ),
    /* A pattern is analyzed once for its type and once as the innermost
       entry's value, however many labels are put on it. */
    test_case(
      "Lifting a pattern is linear in the depth",
      `Quick,
      () => {
        let work = depth => {
          let ty =
            List.fold(List.range(0, depth), ~init="Int", ~f=(ty, _) =>
              "(a=" ++ ty ++ ")"
            );
          let program =
            parse_exp(
              "fun (x : " ++ ty ++ ") -> case x | 1 => 1 | _ => 0 end",
            );
          let before = IdTagged.built^;
          let _ = statics(program);
          Float.of_int(IdTagged.built^ - before);
        };
        check(
          Alcotest.bool,
          "work at depth 16 is under 5 times that at 8",
          true,
          Float.(work(16) < 5. * work(8)),
        );
      },
    ),
    marks(
      "A repeated variable is marked in entries lifted into labeled tuples",
      "fun (((a, a)) : ((a=Int), (a=Int))) -> a",
      ["Duplicate variable", "Duplicate variable"],
    ),
    marks(
      "A repeated variable is marked inside a lifted entry",
      "fun (((x, (x, z))) : (Int, (a=(Int, Int)))) -> x + z",
      ["Duplicate variable", "Duplicate variable"],
    ),
    marks(
      "A missing pattern preserves nested tuple grouping",
      "fun ((true, false), true) -> 1",
      [
        "Function literal is inexhaustive. An example of a missing pattern is ((true, false), false)",
      ],
    ),
    /* Issue 3412: only one that stood in a tuple itself was marked. */
    marks(
      "A repeated variable is marked under ascriptions",
      "fun (x : Int, x : Int) -> x",
      ["Duplicate variable", "Duplicate variable"],
    ),
    marks(
      "A repeated variable is marked in a cons",
      "fun (x::x) -> x",
      [
        "Duplicate variable",
        "Duplicate variable",
        "Function literal is inexhaustive. An example of a missing pattern is []",
      ],
    ),
    marks(
      "A repeated variable is marked in a list",
      "fun [x, x] -> x",
      [
        "Duplicate variable",
        "Duplicate variable",
        "Function literal is inexhaustive. An example of a missing pattern is _:: _:: _:: _",
      ],
    ),
    marks(
      "A repeated variable is marked under constructors",
      "type T = +A(Int) in fun (A(x), A(x)) -> x",
      ["Duplicate variable", "Duplicate variable"],
    ),
    marks(
      "A repeated variable is marked in a constructor's argument",
      "type T = +A(Int, Int) in fun (A(x, x) : T) -> x",
      ["Duplicate variable", "Duplicate variable"],
    ),
    marks(
      "A repeated variable is marked at two depths",
      "fun (x, [(y, x : Int)]) -> y",
      [
        "Duplicate variable",
        "Duplicate variable",
        "Function literal is inexhaustive. An example of a missing pattern is (_, (_, _):: _:: _)",
      ],
    ),
    marks(
      "A repeated variable is marked in a rule",
      "case [1, 2] | x::x::_ => x | _ => 0 end",
      ["Duplicate variable", "Duplicate variable"],
    ),
    /* Such a rule may not match, as any other with an error. */
    marks(
      "A rule after one that repeats a variable is not redundant",
      "case [1] | [] => 0 | x::x => 1 | y::z => 2 end",
      ["Duplicate variable", "Duplicate variable"],
    ),
    no_marks(
      "A variable of an outer pattern is not repeated by an inner one",
      "fun (x : Int) -> fun (x : Int, y : Int) -> x + y",
    ),
    /* Doubling at each dot, this would not finish. */
    no_marks(
      "A long chain of dots on an unknown",
      "fun r -> r" ++ String.concat(List.init(40, ~f=_ => ".a")),
    ),
    /* 2782/F80: what a partial application leaves keeps its labels. */
    no_marks(
      "A label on an argument left by a partial application",
      "let f = fun (x, y) -> x in f(_, _)(a=1, 2)",
    ),
    no_marks(
      "Also where the parameter has it",
      "let f = fun (a=x, b=y) -> x - y in f(a=_, b=_)(a=10, b=3)",
    ),
    no_marks(
      "Also where only one parameter is of unknown type",
      "let f = fun (x : Int, y : ?) -> x in f(_, _)(1, b=2)",
    ),
    no_marks(
      "A label left goes to its place, and moves no argument given before",
      "let f = fun (a=x, b=y, c=z) -> x in f(_, 2, _)(c=1, 3)",
    ),
    no_marks(
      "Also written before",
      "let f = fun (a=x, b=y, c=z) -> x in f(c=_, 2, _)(c=1, 3)",
    ),
    no_marks(
      "A single argument left without a label has its parameter's",
      "let f = fun (a=x, b=y, c=z) -> x in f(c=_, 2, _)(1, b=3)",
    ),
    marks(
      "Another label is unexpected",
      "let f = fun (a=x, b=y, c=z) -> x in f(_, 2, _)(d=1, 3)",
      [
        "Missing label a; expecting labels a, c",
        "Unexpected label d; expecting labels a, c",
      ],
    ),
    no_marks(
      "Also on the only argument left",
      "let f = fun (a=x, b=y) -> x in f(_, 2)(a=1)",
    ),
    marks(
      "It is lost only where the application is written",
      "let f = fun (a=x : Int, b=y : Int) -> x in let g = f(_, 2) in let h : Int -> Int = g in h",
      ["Expecting type Int -> Int but got inconsistent type (a=Int) -> Int"],
    ),
    no_marks(
      "Also if one without a label comes after the one that had it",
      "let f = fun (a=x : Int, y : Int, c=z : Int) -> x in let g : (Int, Int) -> Int = f(c=_, 1, _) in g",
    ),
    no_marks(
      "The arguments left may come in an order that no label says",
      "let f = fun (a=x : Int, b=y : Int, z : Int, c=w : Int) -> x in f(_=_, _, _, 5)",
    ),
    marks(
      "A `_` for an argument left that has a label, as in a call",
      "let f = fun (a=x : Int, b=y : Int) -> x in f(_, _)(_=10, _=3)",
      [
        "Expecting type (a=Int, b=Int) but got inconsistent type (_=Int, _=Int)",
      ],
    ),
    /* 2782/F125: true was put at b, and said to be no Int */
    marks(
      "Labels without a place do not keep the others from theirs",
      "let t : (?, Bool, b=Int) = (c=1, d=2, _=true) in t",
      [
        "Missing label b; expecting label b",
        "Unexpected label c; expecting label b",
        "Unexpected label d; expecting label b",
      ],
    ),
    /* 2782/F140: they were also said to be of the wrong size */
    marks(
      "A label twice in a pattern and its value is only that",
      "let (a=x, a=y) = (a=1, a=2) in x",
      [
        "Duplicate label",
        "Duplicate label",
        "Duplicate label",
        "Duplicate label",
      ],
    ),
    /* 2782/F133: this stopped as it ran */
    marks(
      "An entry written without a label has none, though its type is unknown",
      "let v : ? = 2 in let p = (a=1, v) in let f = fun (a=x : Int, b=y : Int) -> x + y in f(p)",
      ["Missing label b; expecting labels a, b"],
    ),
    no_marks(
      "But it takes one where it is written",
      "let v : ? = 2 in let f = fun (a=x : Int, b=y : Int) -> x + y in f(a=1, v)",
    ),
    /* 2782/F134 */
    marks(
      "Also for to_lvs, wherever the tuple is written",
      "let v : ? = 2 in to_lvs(let x = 1 in (a=x, v))",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    /* With a tuple for a binder, the body's label had no error. */
    marks(
      "A fix of a type without a label takes none",
      "let t : ((?), Int) = fix (p) -> (a=1, 2) in t",
      ["Unexpected label a; no labels were expected"],
    ),
    marks(
      "Also with a tuple for its binder",
      "let t : ((?), Int) = fix ((x, y)) -> (a=1, 2) in t",
      ["Unexpected label a; no labels were expected"],
    ),
    marks(
      "And where the binder's own type fits only in part",
      "let t : ((?), Int) = fix ((x, y) : (?, Bool)) -> (a=1, true) in 0",
      [
        "Expecting type Int but got inconsistent type Bool",
        "Unexpected label a; no labels were expected",
      ],
    ),
    /* 2782/F149 */
    marks(
      "Also with a `_` alone",
      "to_lvs(_=_)",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    no_marks("But without one the argument is the tuple", "to_lvs(_)"),
    marks(
      "And in its partial application",
      "to_lvs(_=?, a=_)",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    /* 2782/F136: it was also said to be of the wrong size */
    marks(
      "A tuple pattern within two labels has one error, as its value has",
      "let (c=x, y) : (d=(c=(c=Int, Int))) = (d=(c=(c=1, 2))) in x",
      ["Unexpected label c; expecting label d"],
    ),
    /* 2782/F122: what is said of the programs of its review */
    marks(
      "A pattern has another label than its own type",
      "let v : ? = (b=1) in let (a=x) : (b=Int) = v in x",
      ["Unexpected label a; expecting label b"],
    ),
    marks(
      "A rule after one that ascribes a label is still marked, as on dev",
      "let v : ? = (b=1) in case v | ((a=x) : (a=Int)) => x | (b=y) => y end",
      [
        "Case expression is inexhaustive. An example of a missing pattern is _",
        "Redundant",
      ],
    ),
    /* 2782/F127: true was put at a, and 1 at the Bool */
    marks(
      "A mistyped label says nothing of the entries beside it",
      "let t : (a=Int, Bool) = (c=1, true) in t",
      [
        "Missing label a; expecting label a",
        "Unexpected label c; expecting label a",
      ],
    ),
    marks(
      "Nor of those before it",
      "let t : (Bool, a=Int) = (true, c=1) in t",
      [
        "Missing label a; expecting label a",
        "Unexpected label c; expecting label a",
      ],
    ),
    marks(
      "Nor in a call",
      "let f = fun (a=x : Int, y : Bool) -> x in f(c=1, true)",
      [
        "Missing label a; expecting label a",
        "Unexpected label c; expecting label a",
      ],
    ),
    /* 2782/F111: the builtins on tuples of any size had missed it */
    no_marks(
      "A label is left also where a builtin takes any number of arguments",
      "omit_all_labels(_, _)(a=1, b=2)",
    ),
    marks(
      "But not another one than is written",
      "to_lvs(a=_, b=0, c=_)(1, b=2)",
      [
        "Missing label c; expecting labels a, c",
        "Unexpected label b; expecting labels a, c",
      ],
    ),
    /* 2782/F119: these were stuck and did not say why */
    marks(
      "An argument left to to_lvs has to have a label",
      "to_lvs(_, _)(1, 2)",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    marks(
      "So has one that is there",
      "to_lvs(a=_, 0)(1)",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    /* 2782/F126: nor did these, as x may be anything */
    marks(
      "An entry written without a label has none, whatever its value is",
      "let x : ? = 1 in to_lvs(x, b=2)",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    marks(
      "Also in a tuple in parentheses, and if its value is a tuple that has one",
      "let x : ? = (a=1) in to_lvs(((x, b=2)))",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    marks(
      "Also beside an argument left",
      "let x : ? = 1 in to_lvs(x, b=_)(2)",
      [
        "All entries in the argument must have labels, but some were not provided: [(label=String, value=?)]",
      ],
    ),
    no_marks(
      "But an entry of a tuple that is not written there may have one",
      "let t : (?, b=Int) = (a=1, b=2) in to_lvs(t)",
    ),
    no_marks("And a hole may be filled with one", "to_lvs(?, b=2)"),
    no_marks("There too", "to_lvs(?, b=_)(2)"),
    no_marks("With labels it has them", "to_lvs(a=_, b=0, c=_)(1, 2)"),
    marks(
      "The table left to group_by_label has to be a list",
      "group_by_label(_, `k`)(1)",
      ["Expecting type [?] but got inconsistent type Int"],
    ),
    no_marks(
      "And may be any list",
      {|group_by_label(_, `k`)([(k="a", b=1)])|},
    ),
    no_marks(
      "But a single argument left is a value of any type",
      "omit_all_labels(_, 0)((a=1, b=2))",
    ),
    no_marks(
      "And without labels there is none",
      "let f = fun (a=x, b=y) -> x - y in f(b=_, a=_)(10, 3)",
    ),
    /* A partial application's single argument misfits as a full one's does. */
    marks(
      "A _ alone is no tuple",
      "let f = fun (_=x : Int) -> x in f(_)(1)",
      ["Expecting type (_=Int) but got inconsistent type Int"],
    ),
    marks(
      "A _ with a _ for its label is a tuple",
      "let f = fun (x : Int) -> x in f(_=_)(_=1)",
      ["Expecting type Int but got inconsistent type (_=Int)"],
    ),
    marks(
      "A _ with a hole for its label is a tuple",
      "let f = fun (x : Int) -> x in f(?=_)",
      ["Expecting type Int but got inconsistent type (?=Int)"],
    ),
    /* What a dot marks, by what is known about its left side */
    no_marks("A dot without a label on a tuple", "(a=1).?"),
    no_marks("Dots without labels on an unknown", "fun r -> r.?.?"),
    no_marks("A dot on an alias of ?", "type T = ? in fun (r : T) -> r.a"),
    no_marks(
      "A dot without a label on an alias of ?",
      "type T = ? in fun (r : T) -> r.?",
    ),
    no_marks("A dot on rows of unknown type", "fun (r : [?]) -> r.a"),
    marks(
      "A bad label after a dot is the only error on an unknown",
      "fun r -> (r.1).a",
      [{|"1" isn't a valid token|}],
    ),
    marks(
      "A bad label after a dot is the only error on rows",
      "[(a=2)].1",
      [{|"1" isn't a valid token|}],
    ),
    marks(
      "A dot without a label on what is no tuple",
      "fun (r : Int) -> r.?",
      ["Expected a module or tuple on the left of the dot"],
    ),
    marks(
      "A dot on rows that are no tuples",
      "[2].a",
      ["Expected a module or tuple on the left of the dot"],
    ),
    /* A recursive type is unrolled wherever a tuple type is taken apart. */
    no_marks(
      "A dot on a recursive record",
      "type T = (a=Int, b=[T]) in fun (r : T) -> r.a",
    ),
    no_marks(
      "A dot on rows of a recursive record",
      "type T = (a=Int, b=[T]) in fun (r : T) -> r.b.a",
    ),
    no_marks(
      "Extending a recursive record",
      "type T = (a=Int, b=[T]) in fun (r : T) -> ((r ... (c=2)).a, ((c=2) ... r).a)",
    ),
    no_marks(
      "A pattern annotated with a recursive record is that record",
      "let p : (rec t -> (x=Int)) = (x=1) in p.x + 1",
    ),
    no_marks(
      "A tuple pattern takes a literal definition's labels",
      "let (a, b) = (a=1, b=2) in a",
    ),
    no_marks(
      "A tuple pattern takes a variable definition's labels",
      "let t = (a=1, b=2) in let (a, b) = t in a",
    ),
    no_marks(
      "A partly labeled tuple pattern takes the label it lacks",
      "let (a, b=b) = (a=1, b=2) in a",
    ),
    no_marks(
      "A nested tuple pattern takes a literal definition's labels",
      "let ((a, b), c) = ((a=1, b=2), c=3) in a",
    ),
    no_marks("A tuple of unknowns takes labels", "(a=1, b=2) : (?, ?)"),
    no_marks(
      "An unknown entry takes the label its type lacks",
      "(a=1, b=2) : (?, b=Int)",
    ),
    no_marks(
      "An entry with an unknown label takes the label its type lacks",
      "(a=1, b=2) : (?=Int, b=Int)",
    ),
    marks(
      "Explicitly unlabeled patterns take no labels",
      "let (_=a, _=b) = (a=1, b=2) in a",
      [
        "Unexpected label a; no labels were expected",
        "Unexpected label b; no labels were expected",
      ],
    ),
    marks(
      "More labels than open entries are marked",
      "let (_=a, b) = (a=1, b=2) in a",
      [
        "Unexpected label a; no labels were expected",
        "Unexpected label b; no labels were expected",
      ],
    ),
    no_marks(
      "A tuple pattern's labels fill an annotation's unknown entries",
      "let (a=x, b=y) : (?, ?) = (1, 2) in x + y",
    ),
    marks(
      "More lacked labels than unknown entries are marked",
      "(a=1, c=2) : (?, b=Int)",
      [
        "Missing label b; expecting label b",
        "Unexpected label a; expecting label b",
        "Unexpected label c; expecting label b",
      ],
    ),
  ];
};

/* An explicit _ takes no label and lines up with an unlabeled entry */
module ExplicitNonlabelSlots = {
  let tests = [
    LetPatternLabels.marks(
      "A labeled definition misfits an explicitly unlabeled pattern",
      "let (_=a, _=b) = (a=1, 2) in a",
      ["Unexpected label a; no labels were expected"],
    ),
    /* b may have any label (2782/F89) */
    LetPatternLabels.no_marks(
      "A labeled definition goes past an explicitly unlabeled pattern",
      "let (_=a, b) = (a=1, 2) in a",
    ),
    LetPatternLabels.marks(
      "A function keeps its explicitly unlabeled parameter",
      "let f = fun (_=a, _=b) -> a in f(a=1, b=2)",
      [
        "Unexpected label a; no labels were expected",
        "Unexpected label b; no labels were expected",
      ],
    ),
    LetPatternLabels.no_marks(
      "A function with an explicitly unlabeled parameter takes a tuple",
      "let f = fun (_=a, _=b) -> a in f(1, 2)",
    ),
    LetPatternLabels.marks(
      "An explicitly unlabeled pattern passes on its entries' types",
      {|let [(_=x, _=y)] = (1, 2) :: [("a", "b")] in x|},
      [
        "Expecting type Int but got inconsistent type String",
        "Expecting type Int but got inconsistent type String",
        "Let expression is inexhaustive. An example of a missing pattern is (_, _):: _:: _",
      ],
    ),
    LetPatternLabels.marks(
      "A singleton explicitly unlabeled parameter rejects a label",
      "let f = fun (_=x) -> x in f(a=1)",
      ["Unexpected label a; no labels were expected"],
    ),
    LetPatternLabels.marks(
      "An explicitly unlabeled case pattern misfits a labeled scrutinee",
      "case (a=1, b=2) | (_=x, _=y) => x end",
      [
        "Expecting type (a=Int, b=Int) but got inconsistent type (_=Int, _=Int)",
      ],
    ),
    LetPatternLabels.marks(
      "A plain pattern passes on an explicitly unlabeled type's entries",
      {|let [(x, y)] = (_=1, _=2) :: [("a", "b")] in x|},
      [
        "Expecting type Int but got inconsistent type String",
        "Expecting type Int but got inconsistent type String",
        "Let expression is inexhaustive. An example of a missing pattern is (_, _):: _:: _",
      ],
    ),
  ];
};

/* A term inside a malformed label is checked like any other, probes
   included (2782/F6) */
module ProbesInLabels = {
  let tests = [
    test_case(
      "A probed term inside a malformed label is a probe target",
      `Quick,
      () => {
        let term = parse_exp("let x = 1 in (x + 1 = 2)");
        let ctx = Builtins.ctx_init(Some(Int));
        let x_uses =
          Id.Map.fold(
            statics(term),
            ~init=[],
            ~f=(~key as id, ~data as info: Info.t, acc) =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => [
                id,
                ...acc,
              ]
            | InfoDrv(_)
            | InfoExp(_)
            | InfoPat(_)
            | InfoTyp(_)
            | InfoTPat(_)
            | InfoMod(_)
            | InfoSig(_)
            | InfoHyp(_)
            | InfoMPat(_)
            | InfoLabel(_)
            | Secondary(_) => acc
            }
          );
        let x_id =
          switch (x_uses) {
          | [id] => id
          | _ => fail("expected one use of x")
          };
        let (m, _) =
          Statics.mk(
            ~probe_ids=Id.Map.singleton(x_id, ()),
            CoreSettings.on,
            ctx,
            term,
          );
        check(
          Alcotest.bool,
          "x's info lists itself as probed",
          true,
          switch (Statics.Map.lookup(x_id, m)) {
          | Some(InfoExp(info)) =>
            SubexpProbeTargets.equal(
              info.probe_targets,
              SubexpProbeTargets.add_self(
                ~is_probed=true,
                ~captures=() => ["x"],
                x_id,
                SubexpProbeTargets.empty,
              ),
            )
          | _ => false
          },
        );
      },
    ),
  ];
};

/* A written label survives a definition's rearrangement (2782/F2) */
module LetDefinitionLabels = {
  let tests = [
    LetPatternLabels.marks(
      "A malformed label in a definition is reported",
      "let (a=x, b=y) = 1+2=3, 4 in x",
      ["Invalid label"],
    ),
  ];
};

/* A partial application checks its arguments' labels as a call does
   (2782/F5) */
module DeferredApLabels = {
  let f = "let f = fun (a=x:Int, b=y:Int) -> x in ";
  let tests = [
    LetPatternLabels.marks(
      "An explicit _ argument misfits a labeled parameter",
      f ++ "f(_=1, _)",
      ["Missing label a; expecting labels a, b"],
    ),
    LetPatternLabels.no_marks(
      "Unlabeled arguments take labels",
      f ++ "f(1, _)",
    ),
    LetPatternLabels.no_marks(
      "A labeled argument finds its field",
      f ++ "f(b=1, _)",
    ),
    LetPatternLabels.marks(
      "An unexpected label is reported once",
      f ++ "f(c=1, _)",
      ["Unexpected label c; expecting labels a, b"],
    ),
    LetPatternLabels.no_marks(
      "An unknown parameter entry takes the label its type lacks",
      "let f = fun (x : (?, b=Int)) -> 1 in f(a=1, _)",
    ),
    LetPatternLabels.no_marks(
      "A parameter of unknown entries takes labels",
      "let f = fun (x, y) -> x in f(a=1, _)",
    ),
    LetPatternLabels.no_marks(
      "An unknown parameter takes a labeled argument",
      "let f = fun x -> x in f(a=_)",
    ),
    LetPatternLabels.no_marks(
      "A hole function takes labeled arguments",
      "?(a=1, _)",
    ),
  ];
};

/* A hole may be filled with a tuple, whatever its label (2782/F14) */
module DotOnHoles = {
  let tests = [
    LetPatternLabels.no_marks("A hole label projects from a hole", "?.?"),
    LetPatternLabels.no_marks("A label projects from a hole", "?.a"),
  ];
};

/* While an entry's label is not known yet, it may be the one asked for */
module OpenEntries = {
  let typed = (name, src, expected) =>
    fully_consistent_typecheck(~normalize=true, name, src, Some(expected));
  let tests = [
    /* 2782/F74 */
    typed(
      "An extension that may replace a field has no known type",
      "let x : (?, Int) = (a=1, 2) in (a=true) ... x",
      unknown(Internal),
    ),
    typed(
      "An extension with a label hole that may collide has no known type",
      "(a=true) ... (?=1)",
      unknown(Internal),
    ),
    typed(
      "An unknown entry collides with no unlabeled one",
      "let x : (?, Int) = (a=1, 2) in (true, 3) ... x",
      prod([bool(), int(), unknown(Internal), int()]),
    ),
    typed(
      "An extension type that may replace a field is unknown",
      "? : ((a=Bool) ... (?, Int))",
      unknown(Internal),
    ),
    /* 2782/F82 */
    typed(
      "A field may be behind a label hole",
      "(?=1).a",
      unknown(Internal),
    ),
    typed(
      "A field may be behind an unknown entry",
      "let x : (?, Int) = (a=1, 2) in x.a",
      unknown(Internal),
    ),
    typed(
      "A field type may be behind a label hole",
      "? : (?=Int)..a",
      unknown(Internal),
    ),
    typed(
      "A label to project may be behind a label hole",
      "project_labels((?=1, b=2), `a`, `b`)",
      prod([parens(unknown(Internal)), int()]),
    ),
    typed(
      "Omitting a label that may be behind a label hole gives no known type",
      "omit_labels((?=1, b=2), `a`)",
      unknown(Internal),
    ),
    LetPatternLabels.marks(
      "A field is missing where every label is known",
      "(_=1, b=2).a",
      ["Label a not found; the tuple's labels are b"],
    ),
    /* 2782/F77 */
    LetPatternLabels.no_marks(
      "A one-entry tuple with a label hole may have the label asked for",
      "(?=1) : (a=Int)",
    ),
    LetPatternLabels.no_marks(
      "A one-entry pattern with a label hole may have the label asked for",
      "case (a=1) | (?=y) => y end",
    ),
    /* 2782/F79 */
    LetPatternLabels.no_marks(
      "An unlabeled entry takes a label from behind a labeled one",
      "(b=1, 2) : (a=Int, ?)",
    ),
    LetPatternLabels.no_marks(
      "An unknown entry leaves the unlabeled one to the label",
      "(2, b=1) : (?, a=Int)",
    ),
    /* 2782/F89 */
    LetPatternLabels.no_marks(
      "A labeled entry leaves the place without a label to one without",
      "(b=1, 2) : (Int, ?)",
    ),
    LetPatternLabels.no_marks(
      "An entry written with _ leaves the label to one without",
      "(_=1, 2) : (a=Int, Int)",
    ),
    LetPatternLabels.no_marks(
      "An entry written with _ goes behind one that takes the label",
      "(2, _=1) : (Int, a=Int)",
    ),
    LetPatternLabels.no_marks(
      "Pattern entries go where their labels let them",
      "fun ((b=x, y) : (Int, ?)) -> (x, y)",
    ),
    LetPatternLabels.marks(
      "An entry that takes two labels keeps its error",
      "let x : (a=(a=Int), b=Int) = (true, 1) in x.a.a + 1",
      ["Expecting type Int but got inconsistent type Bool"],
    ),
    LetPatternLabels.no_marks(
      "Arguments go where their labels let them",
      "let f = fun (x : (a=Int, Int)) -> x in (f(_=1, 2), f(_=1, _))",
    ),
    /* 2782/F76: ? without a label may have one, and `_` may not */
    LetPatternLabels.marks(
      "An unknown value written with _ takes no label",
      "let g = fun (y : ?) -> let t = (_=y, 2) in (t : (a=Int, Int)) in g(1)",
      ["Expecting type (a=Int, Int) but got inconsistent type (_=?, Int)"],
    ),
    /* 2782/F78: exponential before, over 100 s for 16 */
    LetPatternLabels.no_marks(
      "A long chain of projections from an unknown value is checked at once",
      "fun (x : ?) -> x" ++ String.concat(List.init(40, ~f=_ => ".a")),
    ),
  ];
};

/* Only an unlabeled entry takes the label of the field it lines up with;
   one written with _ or ? keeps what it wrote (2782/F3) */
module InferredLabels = {
  let inferred_label_of_one = (name, src, expected) =>
    test_case(name, `Quick, () =>
      check(
        Alcotest.option(Alcotest.string),
        "inferred label",
        expected,
        info_where(
          statics(parse_exp(src)),
          fun
          | Atom(Int(n)) => Bigint.equal(n, Bigint.of_int(1))
          | _ => false,
        ).
          inferred_label,
      )
    );

  /* The inferred label of the pattern variable x in src */
  let inferred_label_of_x = (name, src, expected) =>
    test_case(name, `Quick, () =>
      check(
        Alcotest.option(Alcotest.string),
        "inferred label",
        expected,
        Id.Map.fold(
          statics(parse_exp(src)),
          ~init=None,
          ~f=(~key as _, ~data as info: Info.t, found) =>
          switch (info) {
          | InfoPat({ user_term: { term: Var("x"), _ }, inferred_label, _ }) =>
            Some(inferred_label)
          | InfoPat(_)
          | InfoExp(_)
          | InfoTyp(_)
          | InfoLabel(_)
          | InfoDrv(_)
          | InfoTPat(_)
          | InfoMod(_)
          | InfoSig(_)
          | InfoHyp(_)
          | InfoMPat(_)
          | Secondary(_) => found
          }
        )
        |> Option.value_or_thunk(~default=() => fail("no pattern x")),
      )
    );

  let tests = [
    inferred_label_of_one(
      "An unlabeled entry takes the field's label",
      "(1, b=2) : (a=Int, b=Int)",
      Some("a"),
    ),
    inferred_label_of_one(
      "An entry written with _ takes no label",
      "(_=1, b=2) : (a=Int, b=Int)",
      None,
    ),
    inferred_label_of_one(
      "An entry written with ? takes no label",
      "(?=1, b=2) : (a=Int, b=Int)",
      None,
    ),
    /* Matched by position, an unexpected label set aside */
    inferred_label_of_one(
      "An unlabeled entry matched by position takes the field's label",
      "(c=2, 1) : (Int, b=Int)",
      Some("b"),
    ),
    inferred_label_of_one(
      "An entry written with _ matched by position takes no label",
      "(c=2, _=1) : (Int, b=Int)",
      None,
    ),
    inferred_label_of_x(
      "An unlabeled pattern entry takes the field's label",
      "let (x, b=y) : (a=Int, b=Int) = (a=1, b=2) in x + y",
      Some("a"),
    ),
    inferred_label_of_x(
      "A pattern entry written with _ takes no label",
      "let (_=x, b=y) : (a=Int, b=Int) = (a=1, b=2) in x + y",
      None,
    ),
    inferred_label_of_x(
      "A pattern entry written with ? takes no label",
      "let (?=x, b=y) : (a=Int, b=Int) = (a=1, b=2) in x + y",
      None,
    ),
  ];
};

module TupleExtension = {
  let tests = [
    fully_consistent_typecheck(
      "Tuple extension",
      {|(a=0, 1, b=2) ... (a=1, 3, c=4)|},
      Some(
        prod_entries([
          labeled("a", int()),
          Unlabeled(int()),
          labeled("b", int()),
          Unlabeled(int()),
          labeled("c", int()),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Tuple extension with type alias",
      {|type Person = (name=String, age=Int) in
        type Date = (year=Int, month=Int, day=Int) in

        let p : Person = in
        let d : Date = in
        p ... d|},
      Some(
        prod_entries([
          labeled("name", string()),
          labeled("age", int()),
          labeled("year", int()),
          labeled("month", int()),
          labeled("day", int()),
        ]),
      ),
    ),
    test_case("Tuple extension with non-tuple args", `Quick, () =>
      annotated_tree_test(
        "1 ... 2",
        unknown(Internal),
        FIError.(
          Exp.(
            tuple_extension(
              int(~ann=Some(Marks([TupleExtensionRequiresTuples])), 1),
              int(~ann=Some(Marks([TupleExtensionRequiresTuples])), 2),
            )
          )
        ),
      )
    ),
    test_case("Tuple extension with hole", `Quick, () =>
      annotated_tree_test(
        "? ... (3, 4)",
        unknown(Internal),
        FIError.Exp.(
          tuple_extension(empty_hole(), tuple([int(3), int(4)]))
        ),
      )
    ),
    test_case("Tuple extension with hole in label position", `Quick, () =>
      annotated_tree_test(
        "(?=1, 2) ... (3, 4)",
        prod_entries([
          labeled'(Label.empty_hole(), int()),
          Unlabeled(int()),
          Unlabeled(int()),
          Unlabeled(int()),
        ]),
        FIError.Exp.(
          tuple_extension(
            tuple_entries([labeled'(FIError.Label.empty_hole(), int(1))]),
            tuple([int(2), int(3), int(4)]),
          )
        ),
      )
    ),
  ];
};

module ProductProjection = {
  let tests = [
    fully_consistent_typecheck(
      "Consistent Type-level product projection",
      {|type T = (a=Int, String) in 1 : T..a |},
      Some(int()),
    ),
    test_case("Inconsistent Type-level product projection", `Quick, () => {
      annotated_tree_test(
        {|type T = (a=Int, String) in "" : T..a |},
        int(),
        FIError.(
          Exp.(
            ty_alias(
              TPat.var("T"),
              Typ.(
                prod_entries([labeled("a", int()), Unlabeled(string())])
              ),
              asc(
                string(
                  ~ann=
                    FTemp.Typ.(
                      Some(
                        Marks([
                          ExpectationMismatch({
                            ana:
                              prod_projection(
                                var("T"),
                                FTemp.Label.label("a"),
                              ),
                            syn: string(),
                            written_size: None,
                            is_undecided: false,
                          }),
                        ]),
                      )
                    ),
                  "",
                ),
                Typ.(prod_projection(var("T"), Label.label("a"))),
              ),
            )
          )
        ),
      )
    }),
    test_case("Missing label projection", `Quick, () => {
      FIError.(
        annotated_tree_test(
          {|type T = (a=Int, String) in 1 : T..b |},
          unknown(Internal),
          FIError.Exp.(
            ty_alias(
              TPat.var("T"),
              Typ.(
                prod_entries([labeled("a", int()), Unlabeled(string())])
              ),
              asc(
                int(1),
                Typ.(
                  prod_projection(
                    var("T"),
                    Label.label(
                      ~ann=Some(Marks([Mark.InvalidLabel("b", ["a"])])),
                      "b",
                    ),
                  )
                ),
              ),
            )
          ),
        )
      )
    }),
  ];
};

module ExplicitlyUnlabeledTuples = {
  let tests = [
    fully_consistent_typecheck(
      ~normalize=true,
      "Explicitly unlabeled tuple in let binding",
      {|(_=1) : (_=Int)|},
      Some(prod([int()])),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Multiple elements explicitly unlabeled",
      {|(_=1, _="") : (_=Int, _=String)|},
      Some(prod([int(), string()])),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Explicitly unlabeled elements with implicit type",
      {|(_=1,_="") : (Int, String)|},
      Some(prod([int(), string()])),
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Implicitly unlabeled elements with explicitly unlabeled types",
      {|(1,"") : (_=Int, _=String)|},
      Some(prod([int(), string()])),
    ),
    test_case("Marks are placed on elements", `Quick, () =>
      annotated_tree_test(
        {|(_=1) : (_=String)|},
        prod_entries([labeled'(Label.explicit_non_label(), string())]),
        FIError.(
          Exp.(
            asc(
              tuple_entries([
                labeled'(
                  FIError.Label.explicit_non_label(),
                  int(
                    ~ann=
                      Some(
                        FTemp.Typ.(
                          Marks([
                            ExpectationMismatch({
                              ana: string(),
                              syn: int(),
                              written_size: None,
                              is_undecided: false,
                            }),
                          ])
                        ),
                      ),
                    1,
                  ),
                ),
              ]),
              Typ.(
                parens(
                  prod_entries([
                    labeled'(Label.explicit_non_label(), string()),
                  ]),
                )
              ),
            )
          )
        ),
      )
    ),
    fully_consistent_typecheck(
      ~normalize=true,
      "Explicitly unlabeled tuple extension",
      {|let typed_single : (_=Int) = (_=42) in typed_single|},
      Some(prod([int()])),
    ),
  ];
};
let tests = (
  "Statics.Tuples",
  [
    test_case("Dot and type projection reject explicit nonlabels", `Quick, () =>
      List.iter(
        [
          "(a=1)._",
          "[(a=1)]._",
          "[?]._",
          {|let x : (a=Int).._ = "wrong" in x|},
          "let x : ?.._ = 1 in x",
        ],
        ~f=program =>
        check(
          Alcotest.bool,
          program,
          true,
          List.exists(
            errors(statics(parse_exp(program))), ~f=((_, marks)) =>
            List.exists(
              marks,
              ~f=
                fun
                | Mark.BadLabel(_) => true
                | _ => false,
            )
          ),
        )
      )
    ),
    test_case(
      "Partial application equals tiles have info",
      `Quick,
      () => {
        open Haz3lcore;
        let z =
          Option.value_exn(
            Parser.to_zipper(
              ~root=Exp,
              "let f = fun (a=x, b=y) -> x in f(a=_, b=2)",
            ),
          );
        let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
        let (infos, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
        let tiles = Test_Editing.find_tiles_by_label(["="], Zipper.zip(z));
        check(
          Alcotest.int,
          "both pattern and argument equals tiles are present",
          4,
          List.length(tiles),
        );
        List.iter(tiles, ~f=(tile: Tile.t) =>
          check(
            Alcotest.bool,
            "equals tile has statics info",
            true,
            Option.is_some(Id.Map.find(infos, tile.id)),
          )
        );
      },
    ),
    /* Each lift analyzes the value once, so nesting is linear. */
    test_case(
      "Nested lifts take time linear in their depth",
      `Quick,
      () => {
        let depth = 20;
        let typ =
          List.fold(List.range(1, depth + 1), ~init="[Int]", ~f=(t, i) =>
            "(l" ++ Int.to_string(i) ++ "=" ++ t ++ ")"
          );
        let values =
          String.concat(~sep=", ", List.init(30, ~f=Int.to_string));
        let start = Stdlib.Sys.time();
        ignore(
          statics(
            parse_exp("let p : " ++ typ ++ " = [" ++ values ++ "] in 0"),
          ),
        );
        check(
          Alcotest.bool,
          "under 10 s",
          true,
          Float.(Stdlib.Sys.time() - start < 10.0),
        );
      },
    ),
    test_case(
      "Typechecking fails for unlabeled variable being assigned to labeled tuple",
      `Quick,
      () => {
      annotated_tree_test(
        "let x = (1, 2) in let y : (a=Int, b=Int) = x in y",
        Typ.prod_entries([labeled("a", int()), labeled("b", int())]),
        FIError.(
          Exp.(
            let_(
              Pat.(var("x")),
              parens(tuple([int(1), int(2)])),
              let_(
                Pat.(
                  asc(
                    var("y"),
                    Typ.(
                      parens(
                        prod_entries([
                          labeled("a", int()),
                          labeled("b", int()),
                        ]),
                      )
                    ),
                  )
                ),
                var(
                  ~ann=
                    Some(
                      FTemp.Typ.(
                        Marks([
                          ExpectationMismatch({
                            ana:
                              parens(
                                prod_entries([
                                  labeled("a", int()),
                                  labeled("b", int()),
                                ]),
                              ),
                            syn: prod([int(), int()]),
                            written_size: None,
                            is_undecided: false,
                          }),
                        ])
                      ),
                    ),
                  "x",
                ),
                var("y"),
              ),
            )
          )
        ),
      )
    }),
    fully_consistent_typecheck(
      "Assigning labeled tuple to variable",
      "let x = (l=32) in let y : (l=Int) = x in y",
      Some(prod_entries([labeled("l", int())])),
    ),
    fully_consistent_typecheck(
      "Singleton Labeled Tuple ascription in let",
      "let x : (l=String) = (\"a\") in x",
      Some(prod_entries([labeled("l", string())])),
    ),
    test_case(
      "Singleton Labeled Tuple ascription in let with wrong type should fail",
      `Quick,
      () => {
      annotated_tree_test(
        "let x : (l=String) = 1 in x",
        prod_entries([labeled("l", string())]),
        FIError.(
          Exp.(
            let_(
              Pat.(
                asc(
                  var("x"),
                  Typ.(parens(prod_entries([labeled("l", string())]))),
                )
              ),
              int(
                ~ann=
                  Some(
                    FTemp.Typ.(
                      Marks([
                        ExpectationMismatch({
                          ana: string(),
                          syn: int(),
                          written_size: None,
                          is_undecided: false,
                        }),
                      ])
                    ),
                  ),
                1,
              ),
              var("x"),
            )
          )
        ),
      )
    }),
    fully_consistent_typecheck(
      "Singleton Labeled Tuple with specified label",
      "let x : (l=String) = (l=\"a\") in x",
      Some(prod_entries([labeled("l", string())])),
    ),
    fully_consistent_typecheck(
      "Labeled tuple with multiple labels",
      {|(l=32, l2="")|},
      Some(prod_entries([labeled("l", int()), labeled("l2", string())])),
    ),
    fully_consistent_typecheck(
      "Let statement that adds labels during elaboration",
      {|let x : (name=String, age=Int)= ("Bob", 20) in x|},
      Some(
        prod_entries([labeled("name", string()), labeled("age", int())]),
      ),
    ),
    fully_consistent_typecheck(
      "Duplicate singleton labels",
      {|let y : (l=(l=Int)) = (l=1) in y|},
      Some(
        prod_entries([
          labeled("l", parens(prod_entries([labeled("l", int())]))),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Reconstructed labeled tuple without values",
      {|let x : (l=|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument let with unknown type",
      {|let x : (a=?) = (a=1) in x|},
      Some(prod_entries([labeled("a", unknown(Hole(EmptyHole)))])),
    ),
    fully_consistent_typecheck(
      "nested different singleton labeled arguments",
      {|let x : (b=c=String) = b="" in x|},
      Some(
        prod_entries([
          labeled("b", prod_entries([labeled("c", string())])),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "nested different singleton labeled arguments",
      {|let v = (b=?) in let x : (a=b=c=?) = v in x|},
      Some(
        prod_entries([
          labeled(
            "a",
            prod_entries([
              labeled(
                "b",
                prod_entries([labeled("c", unknown(Hole(EmptyHole)))]),
              ),
            ]),
          ),
        ]),
      ),
    ),
    fully_consistent_typecheck(
      "Wide tuple lifted into a singleton label",
      {|let x : (a=(Int, Int)) = (1, 2) in x|},
      Some(prod_entries([labeled("a", parens(prod([int(), int()])))])),
    ),
    /* A hole can still be filled by a labeled value, so it keeps the whole
       singleton as its type instead of being labeled now. */
    fully_consistent_typecheck(
      "Hole at a singleton labeled type",
      {|? : (a=Int)|},
      Some(prod_entries([labeled("a", int())])),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument function application with unknown type",
      {|(fun a=x->x)(a=1)|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument function application with no labeled param",
      {|(fun a=x->x)(1)|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Wide tuple lifted into a singleton label",
      "let x : (a=(Int, Int)) = (1, 2) in x",
      Some(prod_entries([labeled("a", parens(prod([int(), int()])))])),
    ),
    fully_consistent_typecheck(
      "Wide tuple pattern at a singleton labeled argument",
      "let x : (a=(Int, Int)) -> Int = fun (b, c) -> b in x((1, 2))",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument annotated in pattern",
      "let x : (a=Int) -> Int = fun (a : Int) -> a in x(2)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Hole at a singleton labeled type",
      "? : (a=Int)",
      Some(prod_entries([labeled("a", int())])),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument not labeled in pattern",
      {|let x : (a=Int) -> Int = fun a -> a in x(2)|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Singleton labeled argument annotated in pattern",
      {|let x : (a=Int) -> Int = fun (a : Int) -> a in x(2)|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Wide tuple pattern at a singleton labeled argument",
      {|let x : (a=(Int, Int)) -> Int = fun (b, c) -> b in x((1, 2))|},
      Some(int()),
    ),
    test_case("Unknown label in last position", `Quick, () => {
      annotated_tree_test(
        {|(1, 1.2, z="hello") : (a=Int, b=Float, String)|},
        prod_entries([
          labeled("a", int()),
          labeled("b", float()),
          Unlabeled(string()),
        ]),
        FIError.(
          Exp.(
            asc(
              parens(
                tuple_entries([
                  Unlabeled(int(1)),
                  Unlabeled(float(1.2)),
                  labeled(
                    ~label_ann=
                      Some(Marks([InvalidLabel("z", ["a", "b"])])),
                    "z",
                    string("hello"),
                  ),
                ]),
              ),
              Typ.(
                parens(
                  prod_entries([
                    labeled("a", int()),
                    labeled("b", float()),
                    Unlabeled(string()),
                  ]),
                )
              ),
            )
          )
        ),
      )
    }),
    test_case(
      "Duplicate label synthesis",
      `Quick,
      () => {
        let label_error: option(issue) =
          Some(Marks([DuplicateLabel("a", FTemp.Typ.label("a"))]));
        annotated_tree_test(
          {|(a="hello", a=3)|},
          prod([string(), int()]),
          FIError.(
            Exp.(
              parens(
                tuple_entries([
                  labeled(~label_ann=label_error, "a", string("hello")),
                  labeled(~label_ann=label_error, "a", int(3)),
                ]),
              )
            )
          ),
        );
      },
    ),
    inconsistent_typecheck(
      "Repeated label ascribed to a labeled tuple type",
      {|((a=1, a=2) : (a=Int, b=Int))|},
    ),
    test_case("Bad label projection", `Quick, () => {
      annotated_tree_test(
        {|(1, 2) . 1|},
        unknown(Internal),
        FIError.(
          Exp.(
            dot(
              tuple([int(1), int(2)]),
              FIError.Label.invalid(
                ~ann=Some(Marks([BadToken("1")])),
                "1",
              ),
            )
          )
        ),
      )
    }),
    test_case("Singleton Bad label synthesis", `Quick, () => {
      annotated_tree_test(
        {|(1="hello")|},
        prod_entries([
          labeled'(IdTagged.FreshGrammar.Label.empty_hole(), string()),
        ]),
        FIError.(
          Exp.(
            parens(
              tuple_entries([
                labeled'(
                  FIError.Label.invalid(
                    ~ann=Some(Marks([BadToken("1")])),
                    "1",
                  ),
                  string("hello"),
                ),
              ]),
            )
          )
        ),
      )
    }),
    test_case("Bad label synthesis", `Quick, () => {
      annotated_tree_test(
        {|(1="hello", a=3)|},
        prod_entries([
          labeled'(IdTagged.FreshGrammar.Label.empty_hole(), string()),
          labeled("a", int()),
        ]),
        FIError.(
          Exp.(
            parens(
              tuple_entries([
                labeled'(
                  FIError.Label.invalid(
                    ~ann=Some(Marks([BadToken("1")])),
                    "1",
                  ),
                  string("hello"),
                ),
                labeled("a", int(3)),
              ]),
            )
          )
        ),
      )
    }),
    test_case("Extra Label", `Quick, () => {
      annotated_tree_test(
        {|let extra_label : (Int, a=String) = (c=1, a="hello") in true|},
        bool(),
        FIError.(
          Exp.(
            let_(
              Pat.(
                asc(
                  var(
                    ~ann=Some(Warnings([Pat(UnusedVar("extra_label"))])),
                    "extra_label",
                  ),
                  Typ.(
                    parens(
                      prod_entries([
                        Unlabeled(int()),
                        labeled("a", string()),
                      ]),
                    )
                  ),
                )
              ),
              parens(
                tuple_entries([
                  labeled(
                    ~label_ann=Some(Marks([InvalidLabel("c", ["a"])])),
                    "c",
                    int(1),
                  ),
                  labeled("a", string("hello")),
                ]),
              ),
              bool(true),
            )
          )
        ),
      )
    }),
    test_case(
      "tuple ascribed to non-tuple",
      `Quick,
      () => {
        /* the tuple owns its entries' `=` tiles, so they show its marks */
        let tuple_ann =
          Some(
            Marks([
              ExpectationMismatch({
                ana: FTemp.Typ.int(),
                syn:
                  FTemp.Typ.(
                    prod_entries([labeled("a", int()), labeled("b", int())])
                  ),
                written_size: Some(2),
                is_undecided: false,
              }),
            ]),
          );
        annotated_tree_test(
          {|(a=1, b=2) : Int|},
          FTemp.Typ.int(),
          FIError.(
            Exp.(
              asc(
                parens(
                  tuple_entries(
                    ~ann=tuple_ann,
                    [
                      labeled(~ann=tuple_ann, "a", int(1)),
                      labeled(~ann=tuple_ann, "b", int(2)),
                    ],
                  ),
                ),
                Typ.int(),
              )
            )
          ),
        );
      },
    ),
    fully_consistent_typecheck(
      "Projection from list of labeled tuples",
      {|[(a=1, b=false), (a=2, b=true)].a|},
      Some(list(int())),
    ),
    fully_consistent_typecheck(
      "Projection of labeled tuple with annotation",
      {|((a=1) : (a=Int)).a|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Projection of labeled tuple list with annotation",
      {|([(a=1)] : [(a=Int)]).a|},
      Some(list(int())),
    ),
    test_case(
      "Term left of = is marked as a bad label",
      `Quick,
      () => {
        let info_map = statics(parse_exp("(1 + 1 = 2)"));
        let binop_marks =
          Id.Map.fold(info_map, ~init=[], ~f=(~key as _, ~data as info, acc) =>
            switch (info) {
            | Info.InfoExp({ user_term: { term: BinOp(_), _ }, marks, _ }) =>
              marks @ acc
            | _ => acc
            }
          );
        check(
          Alcotest.bool,
          "the sum carries BadLabel",
          true,
          List.exists(
            ~f=
              (m: Mark.t) =>
                switch (m) {
                | BadLabel(_) => true
                | _ => false
                },
            binop_marks,
          ),
        );
      },
    ),
    test_case("Label not in tuple", `Quick, () => {
      annotated_tree_test(
        {|'a'|},
        unknown(Internal),
        FIError.(
          Exp.(
            label_lit(~ann=Some(Marks([UnexpectedLabelSort("a")])), "a")
          )
        ),
      )
    }),
    test_case("Label pattern not in tuple", `Quick, () => {
      annotated_tree_test(
        {|let 'a' = 1 in 2|},
        int(),
        FIError.(
          Exp.(
            let_(
              Pat.label_lit(
                ~ann=Some(Marks([UnexpectedLabelSort("a")])),
                "a",
              ),
              int(1),
              int(2),
            )
          )
        ),
      )
    }),
    fully_consistent_typecheck(
      "Projection of unknown",
      {|((a=1) : ?) .a|},
      Some(unknown(Internal)),
    ),
    fully_consistent_typecheck(
      "Projection of list of unknown",
      {|([(a=1) : ?]).a|},
      Some(list(unknown(Internal))),
    ),
    test_case(
      "Nested tuple with duplicate labels",
      `Quick,
      () => {
        let duplicate_a_label_exp_ann: option(issue) =
          Some(Marks([DuplicateLabel("a", FTemp.Typ.label("a"))]));
        annotated_tree_test(
          {|((a=1,a=2), 3)|},
          prod([prod([int(), int()]), int()]),
          FIError.(
            Exp.(
              tuple([
                parens(
                  tuple_entries([
                    labeled(
                      ~label_ann=duplicate_a_label_exp_ann,
                      "a",
                      int(1),
                    ),
                    labeled(
                      ~label_ann=duplicate_a_label_exp_ann,
                      "a",
                      int(2),
                    ),
                  ]),
                ),
                int(3),
              ])
            )
          ),
        );
      },
    ),
    test_case(
      "Duplicate labels in patterns count as none",
      `Quick,
      () => {
        let duplicate_a_label_pat_ann: option(issue) =
          Some(Marks([DuplicateLabel("a", FTemp.Typ.label("a"))]));
        annotated_tree_test(
          {|fun (a=a, a=b) -> 1|},
          arrow(prod([unknown(Internal), unknown(Internal)]), int()),
          FIError.(
            Exp.(
              fn(
                Pat.(
                  parens(
                    tuple_entries([
                      labeled(
                        ~label_ann=duplicate_a_label_pat_ann,
                        "a",
                        var(
                          ~ann=Some(Warnings([Pat(UnusedVar("a"))])),
                          "a",
                        ),
                      ),
                      labeled(
                        ~label_ann=duplicate_a_label_pat_ann,
                        "a",
                        var(
                          ~ann=Some(Warnings([Pat(UnusedVar("b"))])),
                          "b",
                        ),
                      ),
                    ]),
                  )
                ),
                int(1),
                None,
                None,
              )
            )
          ),
        );
      },
    ),
    test_case(
      "Duplicate labels in type",
      `Quick,
      () => {
        let duplicate_a: option(issue) =
          Some(Marks([DuplicateLabel("a", FTemp.Typ.label("a"))]));
        annotated_tree_test(
          "(?, ?) : (a=Int, a=String)",
          Typ.prod_entries([labeled("a", int()), labeled("a", string())]),
          FIError.(
            Exp.(
              asc(
                tuple([empty_hole(), empty_hole()]),
                Typ.(
                  prod_entries([
                    labeled(~label_ann=duplicate_a, "a", int()),
                    labeled(~label_ann=duplicate_a, "a", string()),
                  ])
                ),
              )
            )
          ),
        );
      },
    ),
    test_case(
      "Duplicate label leaves non-labeled unaffected",
      `Quick,
      () => {
        let duplicate_a: option(issue) =
          Some(Marks([DuplicateLabel("a", FTemp.Typ.label("a"))]));
        annotated_tree_test(
          "? : (a=Int, a=String, Float)",
          Typ.prod_entries([
            labeled("a", int()),
            labeled("a", string()),
            Unlabeled(float()),
          ]),
          FIError.(
            Exp.(
              asc(
                empty_hole(),
                Typ.(
                  prod_entries([
                    labeled(~label_ann=duplicate_a, "a", int()),
                    labeled(~label_ann=duplicate_a, "a", string()),
                    Unlabeled(float()),
                  ])
                ),
              )
            )
          ),
        );
      },
    ),
  ]
  @ ShapeMessages.tests
  @ LetPatternLabels.tests
  @ ExplicitNonlabelSlots.tests
  @ OpenEntries.tests
  @ ProbesInLabels.tests
  @ LetDefinitionLabels.tests
  @ DeferredApLabels.tests
  @ DotOnHoles.tests
  @ InferredLabels.tests
  @ TupleExtension.tests
  @ ProductProjection.tests
  @ ExplicitlyUnlabeledTuples.tests
  @ [
    reports_errors(
      0,
      "A labeled pattern against a tuple whose label is a hole has no invalid label",
      "case (?=?) | (a=1) => ? | _ => ? end",
    ),
    reports_errors(
      0,
      "A labeled expression against a tuple whose label is a hole has no invalid label",
      "(a=1) : (?=?)",
    ),
    reports_errors(
      0,
      "A labeled pattern against a tuple with a label hole and a known label has no invalid label",
      "case (?=?, b=2) | (a=1, b=2) => ? | _ => ? end",
    ),
    reports_errors(
      0,
      "A labeled expression against a tuple with a label hole and a known label has no invalid label",
      "(a=1, b=2) : (?=?, b=Int)",
    ),
  ],
);
