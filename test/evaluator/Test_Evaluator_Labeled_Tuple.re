open Alcotest;
open Language;
open Test_Evaluator_Prelude;

open IdTagged.FreshGrammar;
open Exp;

let tests = (
  "Evaluator.LabeledTuples",
  [
    test_case(
      "Automatic label insertion in pattern for labeled tuple", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let x : (a=Int) -> Int = fun a -> a in x(2)|},
      )
    ),
    test_case("Ascription removal for labels in let pattern", `Quick, () => {
      parse_and_evaluate_test("(a=1)", {|let x : (a=Int) = (a=1) in x|})
    }),
    test_case("Repeated label ascribed to a labeled tuple type", `Quick, () =>
      parse_and_evaluate_test("(a=1, a=2)", {|((a=1, a=2) : (a=Int, b=Int))|})
    ),
    /* Elaboration takes the `_=` off a pattern's field and leaves it on an
       expression's; the pattern binds what the field holds. */
    test_case("A pattern binds the value of a field marked _=", `Quick, () =>
      List.iter(
        [
          ("2", {|let (_=x) = (_=1) in x + 1|}),
          ("3", {|let (x, y) = (_=1, 2) in x + y|}),
          ("2", {|case (_=1) | (_=x) => x + 1 end|}),
          ("3", {|(fun (x, y) -> x + y)(_=1, 2)|}),
          ("3", {|let (a=x, y) = (a=1, _=2) in x + y|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Only a pattern with no label of its own does: one that names a label
       meets the `_=` field as it is, and doesn't match it. */
    test_case("A labeled pattern doesn't bind a field marked _=", `Quick, () =>
      List.iter(
        [
          (
            "0",
            {|let t : ? = (_=1, 2) in case t | (a=x, y) => x | _ => 0 end|},
          ),
          (
            "0",
            {|let t : ? = ((_=1), 2) in case t | ((a=x), y) => x | _ => 0 end|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* TODO: decide which label a _= field takes at a labeled entry; until
       then its value is left under the entry's cast, stuck. */
    test_case(
      "A _= field cast to a labeled entry at run time stays under the entry's cast",
      `Quick,
      () =>
      check(
        /* compared with the `_=` marks kept: the casts are on the bare
           values, not on `_=` fields */
        testable(
          Fmt.using(Language.Exp.show, Fmt.string),
          Equality.(
            equality({
              ...syntactic_settings,
              ignore_parens: true,
            })
          ).
            exp,
        ),
        "let t : ? = (_=1, _=2) in (t : (a=Int, b=Int))",
        tuple([
          asc(int(1), Typ.tup_label(Typ.label("a"), Typ.int())),
          asc(int(2), Typ.tup_label(Typ.label("b"), Typ.int())),
        ]),
        parse_and_evaluate(
          {|let t : ? = (_=1, _=2) in (t : (a=Int, b=Int))|},
        ),
      )
    ),
    /* A cast pushed onto a labeled field goes on to what the field holds,
       all the way down when evaluating in one go. */
    test_case("A cast on a lifted field finishes", `Quick, () =>
      List.iter(
        [
          ("(x=())", {|() : (x=?)|}),
          ("(x=())", {|let p : (x=?) = () in p|}),
          ("(a=(b=1))", {|(a=(b=1)) : (a=(b=?))|}),
          ("(a=1, b=(c=2))", {|(a=1, b=(c=2)) : (a=?, b=(c=Int))|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* A deferred application is a function, so it becomes the field of a
       one-field record it is cast to, as a `fun` does. */
    test_case(
      "A deferred application lifts into a singleton label", `Quick, () =>
      List.iter(
        [
          (
            "3",
            {|let add = fun (x, y) -> x + y in let v : ? = add(_, 1) in let r : (a=Int -> Int) = v in r.a(2)|},
          ),
          (
            "3",
            {|let add = fun (x, y) -> x + y in let r : (a=Int -> Int) = add(_, 1) in r.a(2)|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Whether a value takes a one-field record's label is decided by the
       head of its own type, with a recursive type unrolled: `rec t -> ?`
       is unknown, and `rec t -> (x=Int)` already has the label. */
    test_case(
      "A recursive type is unrolled to decide a singleton lift", `Quick, () =>
      List.iter(
        [
          ("(x=1)", {|let p : (rec t -> ?) = (x=1) in p|}),
          ("(x=1)", {|case (x=1) | (p : (rec t -> ?)) => p end|}),
          ("1", {|let p : (rec t -> ?) = (x=1) in p.x|}),
          ("1", {|let p : (rec t -> (x=Int)) = (x=1) in p.x|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Labels stack: a tuple expected at a one-field label becomes that
       field, rather than the label being refused for arity. */
    test_case("Wide tuple lifted into a singleton label", `Quick, () =>
      parse_and_evaluate_test("(a=(1, 2))", {|(1, 2) : (a=(Int, Int))|})
    ),
    test_case("Wide tuple pattern lifted into a singleton label", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let f : (a=(Int, Int)) -> Int = fun (x, y) -> x in f((1, 2))|},
      )
    ),
    /* The function's type has the label, not only its parameter's pattern:
       each is applied at that type. */
    test_case("A parameter lifted into a singleton label", `Quick, () =>
      List.iter(
        [
          (
            {|"x!"|},
            {|let f : (name=String) -> String = fun name -> name ++ "!" in f("x")|},
          ),
          ("2", {|let f : (a=Int) -> Int = fun (a : Int) -> a + 1 in f(1)|}),
          ("2", {|let f : (a=Int) -> Int = fun (b : Int) -> b + 1 in f(1)|}),
          (
            "3",
            {|let f : (a=(Int, Int)) -> Int = fun (x, y) -> x + y in f((1, 2))|},
          ),
          (
            "2",
            {|let f : (a=(b=Int)) -> Int = fun (b : Int) -> b + 1 in f(1)|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* A value that already has the labeled type must not be lifted into a
       further field: the label is in its type, not in its syntax. */
    test_case(
      "Ascribing a variable that already has the record type", `Quick, () =>
      parse_and_evaluate_test("(a=1)", {|let r = (a=1) in r : (a=Int)|})
    ),
    test_case(
      "Annotating a variable that already has the record type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let r = (a=1) in let x : (a=Int) = r in x|},
      )
    ),
    test_case(
      "Ascribing a call that already returns the record type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let f = fun _ -> (a=1) in f(()) : (a=Int)|},
      )
    ),
    /* Of unknown type, it may still be the record at runtime: the cast
       decides, so it isn't wrapped again. */
    test_case(
      "Ascribing a variable of unknown type that is the record", `Quick, () =>
      parse_and_evaluate_test("(a=1)", {|let r : ? = (a=1) in r : (a=Int)|})
    ),
    test_case(
      "Annotating a variable of unknown type that is the record", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let r : ? = (a=1) in let x : (a=Int) = r in x|},
      )
    ),
    test_case(
      "Ascribing a call of unknown type that returns the record", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1)",
        {|let f : ? -> ? = fun x -> (a=x) in f(1) : (a=Int)|},
      )
    ),
    /* One that isn't the record is lifted when the cast or the pattern
       meets it, as it would have been by its type. */
    test_case(
      "Annotating a variable of unknown type that isn't the record", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let v : ? = 1 in let r : (a=Int) = v in r.a|},
      )
    ),
    test_case(
      "Matching a variable of unknown type that isn't the record", `Quick, () =>
      parse_and_evaluate_test(
        "1",
        {|let f = fun (y : ?) -> let (a=x) = y in x in f(1)|},
      )
    ),
    test_case(
      "Matching a case scrutinee of unknown type that isn't the record",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        {|let f = fun (y : ?) -> case y | (a=x) => x | _ => 0 end in f(1)|},
      )
    ),
    /* Each branch is lifted, or not, by its own type: the whole's is `Int`
       here though one branch is the record. */
    test_case("A branch that is the record isn't wrapped again", `Quick, () =>
      List.iter(
        [
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = if true then v else 1 in x.a|},
          ),
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = case 0 | 0 => v | _ => 1 end in x.a|},
          ),
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = if true then (if true then v else 1) else 3 in x.a|},
          ),
          (
            "2",
            {|let v : ? = (a=2) in let x : (a=Int) = (let z = 1 in if z == 1 then v else z) in x.a|},
          ),
          (
            "(a=(b=1))",
            {|let v : ? = (b=1) in let x : (a=(b=Int)) = if true then v else 1 in x|},
          ),
          (
            "2",
            {|let g : Int -> (a=Int) = fun n -> (let v : ? = (a=2) in if n > 0 then v else 1) in g(1).a|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* Which branch runs isn't known, but that the value is a record is. */
    test_case("An undecided if or case is the record all the same", `Quick, () =>
      List.iter(
        [
          {|let x : (a=Int) = if ? then 1 else 2 in let (a=y) = x in 5|},
          {|let x : (a=Int) = case ? | 1 => 1 | _ => 2 end in let (a=y) = x in 5|},
          {|let x : (a=(b=Int)) = if ? then 1 else 2 in let (a=(b=y)) = x in 5|},
          {|let v : ? = (a=2) in let x : (a=Int) = if ? then v else 1 in let (a=y) = x in 5|},
          {|let x : (a=Int) = if true then ? else 1 in let (a=y) = x in 5|},
        ],
        ~f=program =>
        parse_and_evaluate_test("5", program)
      )
    ),
    /* Every branch is an Int, so the whole is lifted, not its branches. */
    test_case("Branches of known type are not lifted apart", `Quick, () =>
      List.iter(
        [
          (
            "(a=if ? then 1 else 2)",
            {|let x : (a=Int) = if ? then 1 else 2 in x|},
          ),
          (
            "(a=(b=if ? then 1 else 2))",
            {|let x : (a=(b=Int)) = if ? then 1 else 2 in x|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    test_case("A branch that isn't the record is lifted", `Quick, () =>
      List.iter(
        [
          (
            "2",
            {|let v : ? = 2 in let x : (a=Int) = if true then v else 1 in x.a|},
          ),
          (
            "1",
            {|let v : ? = 2 in let x : (a=Int) = if false then v else 1 in x.a|},
          ),
          /* no pattern here casts the argument: the branch does */
          (
            "2",
            {|let f : (a=Int) -> Int = fun r -> r.a in let v : ? = 2 in f(if true then v else 1)|},
          ),
          ("2", {|let x : (a=Int) = if true then 2 else (a=1) in x.a|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* A binder's pattern gives the value its type, so it takes a record
       under another label as its field, as statics does when the value's
       type is known. A rule's pattern is checked against the scrutinee:
       there a record under another label is another record, and the
       rules tell them apart, as they do on a typed scrutinee. */
    test_case(
      "A record under another label: a binder takes it, a rule passes it",
      `Quick,
      () =>
      List.iter(
        [
          ("(b=1)", {|let (a=x) = (b=1) in x|}),
          (
            "(b=1)",
            {|let f = fun (y : ?) -> let (a=x) = y in x in f((b=1))|},
          ),
          (
            {|"b"|},
            {|let t : ? = (b=1) in case t | (a=x) => "a" | (b=y) => "b" end|},
          ),
          (
            "0",
            {|let f = fun (y : ?) -> case y | (a=x) => x | _ => 0 end in f((b=1))|},
          ),
          (
            "2",
            {|let t : ? = (c=(b=1), d=2) in case t | (c=(a=x), d=y) => 0 | (c=(b=x), d=y) => x + 1 end|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    test_case(
      "A record of known type passes a rule for another label", `Quick, () =>
      List.iter(
        [
          ({|"b"|}, {|case (b=1) | (a=x) => "a" | (b=y) => "b" end|}),
          ({|"b"|}, {|case (b=1) | a=x => "a" | b=y => "b" end|}),
          ({|"b"|}, {|case (b="s") | (a=1) => "a" | (b=y) => "b" end|}),
          (
            "2",
            {|case (c=(b=1), d=2) | (c=(a=x), d=y) => 0 | (c=(b=x), d=y) => x + 1 end|},
          ),
          (
            "2",
            {|case [(b=1)] | [(a=x)] => 0 | [(b=x)] => x + 1 | _ => 9 end|},
          ),
          (
            "2",
            {|type T = L((b=Int)) + M in case L((b=1)) | L((a=x)) => 0 | L((b=x)) => x + 1 | _ => 9 end|},
          ),
          (
            "1",
            {|let f = fun (y : (b=Int)) -> case y | (a=x) => 0 | (b=y) => y end in f(1)|},
          ),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    /* The field may itself be the record the rule names. */
    test_case(
      "A rule for a record inside a field is lifted to the field", `Quick, () =>
      List.iter(
        [
          ("1", {|case (b=(a=1)) | (a=x) => x end|}),
          ("1", {|case (b=(c=(a=1))) | (a=x) => x end|}),
          ("1", {|let v : ? = (a=1) in case (b=v) | (a=x) => x end|}),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    test_case("Ascribing a record of other labels of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=(b=1))",
        {|let v : ? = (b=1) in v : (a=(b=Int))|},
      )
    ),
    /* A function value is a closure: the whole closure becomes the field,
       or the record is stuck inside it. */
    test_case("Lifting a function of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let v : ? = fun z -> z + 1 in let r : (a=Int -> Int) = v in r.a(1)|},
      )
    ),
    test_case("Matching a lifted function of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "2",
        {|let v : ? = fun z -> z + 1 in let r : (a=Int -> Int) = v in case r | (a=g) => g(1) end|},
      )
    ),
    test_case("Ascribing a tuple of unknown type", `Quick, () =>
      parse_and_evaluate_test(
        "(a=(1, 2))",
        {|let v : ? = (1, 2) in v : (a=(Int, Int))|},
      )
    ),
    /* Statics lifts at a one-field labeled type, not at a recursive type
       that unrolls to one, which would lift without end. */
    test_case("A cast to a recursive labeled type doesn't lift", `Quick, () =>
      parse_and_evaluate_test(
        "1 : rec t -> (a=t)",
        {|let v : ? = 1 in v : rec t -> (a=t)|},
      )
    ),
    test_case("Labeled tuple field access", `Quick, () =>
      parse_and_evaluate_test("1", {|(a=1,b=2).a|})
    ),
    test_case(
      "A value lifted into a singleton tuple keeps its elaboration's labels",
      `Quick,
      () =>
      parse_and_evaluate_test(
        "1",
        {|let f = fun (t : (a=(b=Int, c=Int))) -> t.a.b in f((1, 2))|},
      )
    ),
    test_case(
      "A module lifted into a singleton tuple runs as if labelled by hand",
      `Quick,
      () =>
      evaluation_test(
        "lifted module",
        evaluate(
          elaborate(
            parse_exp({|let x : (a=(y=Int)) = (a={ let y = 1 }) in x.a.y|}),
          ),
        ),
        elaborate(
          parse_exp({|let x : (a=(y=Int)) = { let y = 1 } in x.a.y|}),
        ),
      )
    ),
    test_case("Anonymous function with explicit label", `Quick, () => {
      parse_and_evaluate_test(
        "5",
        {|let fn : (a=String) -> Int =
  fun (a=a : String) -> string_length(a)
in fn("hello")|},
      )
    }),
    test_case("Anonymous function without explicit label", `Quick, () => {
      parse_and_evaluate_test(
        "5",
        {|let fn : (a=String) -> Int =
            fun (a : String) -> string_length(a)
          in fn("hello")|},
      )
    }),
    test_case("Inconsistent labels", `Quick, () => {
      parse_and_evaluate_test(
        {|(a=3 : Bool, b= "": Float)|}, // TODO This is a bug
        {|(a=3, b="") : (c=Bool, d=Float)|},
      )
    }),
    test_case("Dot operation for missing label", `Quick, () =>
      parse_and_evaluate_test("(a=1,b=2).c", "(a=1,b=2).c")
    ),
    test_case(
      "Unlabeled pattern binds a labeled element's value, not its label (#2070)",
      `Quick,
      () =>
      parse_and_evaluate_test("3", {|let (a,b,c) = (?=1, 2, b=3) in c|})
    ),
    test_case("Desructuring labeled tuple", `Quick, () =>
      parse_and_evaluate_test(
        "(1, 2, 3.0)",
        {|let (a=a', b=b', c) = (a=1, b=2, 3.0) in (a',b',c)|},
      )
    ),
    test_case("Labeled tuple projection", `Quick, () =>
      evaluation_test(
        "(a=1, b=2, c=?).a",
        int(1),
        dot(
          tuple([
            tup_label(label("a"), int(1)),
            tup_label(label("b"), int(2)),
            tup_label(label("c"), empty_hole()),
          ]),
          label("a"),
        ),
      )
    ),
    test_case("hole field projection", `Quick, () =>
      parse_and_evaluate_test("?.a", "?.a")
    ),
    test_case(
      "Indet projection",
      `Quick,
      () => {
        parse_and_evaluate_test("(true) . a", "(true) . a");
        parse_and_evaluate_test("((true) . a): Int", "((true) . a): Int");
        parse_and_evaluate_test(
          ~msg="Duplicate labels projected are indet",
          "(a=1, a=2).a",
          {|(a=1, a=2).a|},
        );
      },
    ),
    test_case(
      "Extension",
      `Quick,
      () => {
        parse_and_evaluate_test("(a=1,b=2,c=3)", {|(a=1, b=2) ... (c=3)|});
        parse_and_evaluate_test("(1,2,3,4)", {|(1, 2) ... (3, 4)|});
        parse_and_evaluate_test(
          "(a=1, b=2, 3, c=4)",
          {|(a=0, b=2) ... (a=1, 3, c=4)|},
        );
      },
    ),
    test_case("labeled tuple multi-label selection", `Quick, () =>
      parse_and_evaluate_test(
        "(a=1, b=2)",
        {|select_labels((a=1,b=2,c=3), `a`, `b`)|},
      )
    ),
    test_case("labeled tuple multi-label projection", `Quick, () =>
      parse_and_evaluate_test(
        "(3, 1, 3)",
        {|project_labels((a=1,b=2,c=3), `c`, `a`, `c`)|},
      )
    ),
    test_case("Omit labels", `Quick, () =>
      parse_and_evaluate_test(
        "(c=3)",
        {|omit_labels((a=1,b=2,c=3), `a`, `b`)|},
      )
    ),
    test_case("Omit all labels", `Quick, () =>
      parse_and_evaluate_test(
        "(1,2,3,4)",
        {|omit_all_labels((a=1,b=2,3,c=4))|},
      )
    ),
    test_case("Explicitly unlabeled tuple entry", `Quick, () =>
      parse_and_evaluate_test("1", {|let (_=x) = (_=1) in x|})
    ),
  ],
);
