/* Which expressions and patterns are put into a tuple of one label where one is
   expected.
   A tuple literal with labels of its own is not: its labels are read as they
   are written. A reference already has its type. */
open Alcotest;
open Language;
open Test_Statics_Prelude;
module Gen = QCheck.Gen;

let parse_exp = AtOnce.exp;

/* The errors and the result of a program, which runs also with errors */
let run = (src: string) => {
  let (map, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(src),
    );
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  (List.sort(messages(map), ~compare=String.compare), result);
};

let outcome = src => {
  let (errors, v) = run(src);
  (errors, Test_LabelSoundness.show(v));
};

let gives = (name, programs) =>
  test_case(name, `Quick, () =>
    List.iter(programs, ~f=((src, errors, result)) =>
      check(
        pair(list(string), string),
        src,
        (errors, result),
        outcome(src),
      )
    )
  );
let accepted = (name, programs) =>
  gives(name, List.map(programs, ~f=((src, result)) => (src, [], result)));

let unexpected = (label, expected) =>
  Printf.sprintf("Unexpected label %s; expecting label %s", label, expected);

let f = "let f = fun (c=p : (a=Int, b=Int)) -> p in ";
let y = "let y : (c=(a=Int, b=Int)) = ";
let a_b = "(a=1, b=2)";
let a_and_b = [unexpected("a", "c"), unexpected("b", "c")];

/* A literal's entries, as Test_LabelSoundness writes them, and a place where a
   tuple of one label is expected: a program with `@` for that tuple's type and
   `$` for the literal */
type literal = {
  entries: list((string, string)),
  label: string,
  /* The type of the label's field, and the literal as a value of it */
  field: (string, string),
  place: string,
};

let written = Test_LabelSoundness.written;
let type_of = entries =>
  written(
    List.map(entries, ~f=((l, v)) =>
      (l, Test_LabelSoundness.type_of_value(v))
    ),
  );

let literal: Gen.t(literal) = {
  open Gen;
  let ( let* ) = (>>=);
  let* n = int_range(1, 3);
  let* names = shuffle_list(["a=", "b=", "c="]);
  let* entries =
    flatten_list(
      List.map(
        List.take(names, n),
        ~f=name => {
          let* l =
            oneof_list_weighted([
              (4, name),
              (1, "_="),
              /* A single value in parentheses is no tuple */
              (3, n == 1 ? name : ""),
            ]);
          let* v = oneof_list(["1", "true"]);
          return((l, v));
        },
      ),
    );
  let* label = oneof_list(["a", "b", "c", "d"]);
  let ty = type_of(entries);
  let value_written = entries =>
    switch (entries) {
    | [_] => written(entries)
    | _ =>
      written(
        List.map(entries, ~f=((l, v)) =>
          (String.equal(l, "_=") ? "" : l, v)
        ),
      )
    };
  let* field =
    oneof_list([
      (ty, value_written(entries)),
      ("(e=" ++ ty ++ ")", "(e=" ++ value_written(entries) ++ ")"),
      ("?", value_written(entries)),
    ]);
  let* place =
    oneof_list([
      "let y : @ = $ in y",
      "let y : @ = ($) in y",
      "let f = fun (y : @) -> y in f($)",
      "$ : @",
      "let y : @ = if true then $ else ? in y",
      "let y : @ = case 1 | 1 => $ | _ => ? end in y",
      "let y : @ = let z = 1 in $ in y",
      "let (y, z) : (@, Int) = ($, 1) in y",
    ]);
  return({
    entries,
    label,
    field,
    place,
  });
};

let program = ({ label, field, place, _ }, tuple) =>
  place
  |> String.substr_replace_all(
       ~pattern="@",
       ~with_="(" ++ label ++ "=" ++ fst(field) ++ ")",
     )
  |> String.substr_replace_all(~pattern="$", ~with_=tuple);

let print = literal => program(literal, written(literal.entries));

/* Whether entries are the one that is expected, and the errors on their labels
   if not */
let label_errors = ({ entries, label, _ }: literal): (bool, list(string)) => {
  let names =
    List.filter_map(entries, ~f=((l, _)) =>
      switch (l) {
      | ""
      | "_=" => None
      | _ => Some(String.chop_suffix_exn(l, ~suffix="="))
      }
    );
  let fits =
    List.length(entries) == 1 && List.equal(String.equal, names, [label]);
  let expected =
    switch (List.filter(names, ~f=name => !String.equal(name, label)), names) {
    | _ when fits => []
    | ([], []) => []
    | ([], [_, ..._]) => [
        Printf.sprintf(
          "Expecting a tuple of 1 element but got %d elements",
          List.length(entries),
        ),
      ]
    | (others, _) =>
      List.map(others, ~f=unexpected(_, label))
      |> List.sort(~compare=String.compare)
    };
  (fits, expected);
};

/* A literal with a name for a label is refused, unless it is the one entry
   that is expected. The value has the type of the field, so there is no other
   error. Recovery can only insert a wrapper around a pattern. */
let refused_with =
    (~pattern=false, literal, src, ~result as expected_result): bool => {
  let (errors, v) = run(src);
  let result = Test_LabelSoundness.show(v);
  let (fits, expected) = label_errors(literal);
  if (!List.equal(String.equal, errors, expected)) {
    QCheck.Test.fail_reportf(
      "`%s` has the errors [%s], not [%s]",
      src,
      String.concat(~sep="; ", errors),
      String.concat(~sep="; ", expected),
    );
  };
  /* An already matching name receives the field itself. Only the
     field's value can then be wrapped by more specific type information. */
  let (ty, field) = literal.field;
  let expected_result =
    if (fits && pattern) {
      "[" ++ field ++ "]";
    } else if (fits && String.equal(ty, "?")) {
      field;
    } else {
      expected_result;
    };
  let rejected = !pattern && !List.is_empty(expected);
  let correct =
    rejected
      ? Test_LabelSoundness.shows_why(v)
      : pattern
          ? Alcotest.equal(
              Test_Evaluator_Prelude.dhexp_typ,
              parse_exp(expected_result),
              v,
            )
          : String.equal(result, expected_result);
  if (!correct) {
    QCheck.Test.fail_reportf(
      "`%s` gives %s, expected %s%s",
      src,
      result,
      rejected ? "a failed cast instead of " : "",
      expected_result,
    );
  };
  true;
};
let as_field = ({ label, field, _ }) =>
  "(" ++ label ++ "=" ++ snd(field) ++ ")";
let refused_if_labels_do_not_fit = literal =>
  refused_with(literal, print(literal), ~result=as_field(literal));

/* The same of a pattern that is written as the literal is, for a function's
   parameter: each variable gets its value. */
let pattern_program = ({ entries, label, field, _ } as literal) => {
  let vars = List.mapi(entries, ~f=(i, _) => "p" ++ Int.to_string(i));
  Printf.sprintf(
    "let f : (%s=%s) -> Any = fun %s -> [%s] in f%s",
    label,
    fst(field),
    written(List.map2_exn(entries, vars, ~f=((l, _), var) => (l, var))),
    String.concat(~sep=", ", vars),
    as_field(literal),
  );
};
let pattern_refused_if_labels_do_not_fit = ({ entries, _ } as literal) =>
  refused_with(
    literal,
    pattern_program(literal),
    ~pattern=true,
    ~result=
      "[" ++ String.concat(~sep=", ", List.map(entries, ~f=snd)) ++ "]",
  );

/* A variable lacking the requested label is rejected even where
   writing its definition in place would have supplied that label. */
let rejected_by_name = (literal): bool => {
  let { entries, field, _ } = literal;
  let src =
    "let x = "
    ++ written(entries)
    ++ " in "
    ++ program(
         {
           ...literal,
           field: ("?", snd(field)),
         },
         "x",
       );
  let (fits, _) = label_errors(literal);
  let (errors, _) = outcome(src);
  Bool.equal(fits, List.is_empty(errors))
  || QCheck.Test.fail_reportf(
       "rejected_by_name: %s, errors [%s]",
       src,
       String.concat(~sep=", ", errors),
     );
};

/* An invalid label is marked where written and the missing wrapper
   is still missing when the program runs. */
let refused = (name, programs) =>
  test_case(name, `Quick, () =>
    List.iter(
      programs,
      ~f=((src, expected)) => {
        let (map, elab) = Test_LabelSoundness.statics(parse_exp(src));
        check(
          list(string),
          src,
          expected,
          List.sort(messages(map), ~compare=String.compare),
        );
        let v = Test_LabelSoundness.evaluate(elab);
        check(bool, src, true, Test_LabelSoundness.shows_why(v));
      },
    )
  );

let law = (~quick=20, ~print=print, name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count=300,
    name,
    QCheck.make(~print, literal),
    holds,
  );

let tests = (
  "LabeledLiteral",
  [
    /* The error is one, on the label, and names both. */
    Test_LabelMarks.marked(
      "The label of a literal where another is expected",
      "let t : (a=(b=Int)) = (⟦b⟧=1) in t",
      unexpected("b", "a"),
    ),
    Test_LabelMarks.marked(
      "A label written for another is not looked for in the field",
      "let t : (a=(x=Int, y=Int)) = (⟦b⟧=(x=1, y=2)) in t",
      unexpected("b", "a"),
    ),
    Test_LabelMarks.marked(
      "A literal with some labels",
      "let t : (c=(Int, b=Int)) = (1, ⟦b⟧=2) in t",
      unexpected("b", "c"),
    ),
    Test_LabelMarks.marked(
      "A literal with the label expected, and another",
      "let t : (a=(a=Int, b=Int)) = (a=1, ⟦b⟧=2) in t",
      unexpected("b", "a"),
    ),
    Test_LabelMarks.marked(
      "A label that a type further within expects",
      "let t : (d=(c=(a=Int, d=Int))) = (⟦a⟧=1, d=2) in t",
      unexpected("a", "d"),
    ),
    Test_LabelMarks.marked(
      "A literal around another",
      "let t : (d=(c=(a=Int, b=Int))) = (⟦c⟧=(a=1, b=2)) in t",
      unexpected("c", "d"),
    ),
    refused(
      "Refusing a label also leaves the cast stuck",
      [
        ("let t : (a=(b=Int)) = (b=1) in t.a.b", [unexpected("b", "a")]),
        (f ++ "f(a=1, b=2)", a_and_b),
        (f ++ "f((a=1, b=2))", a_and_b),
        (f ++ "(a=1, b=2) |> f", a_and_b),
        (y ++ a_b ++ " in y.c", a_and_b),
        (y ++ "((a=1, b=2)) in y.c", a_and_b),
        (a_b ++ " : (c=(a=Int, b=Int))", a_and_b),
        ("type T = +A(c=(a=Int, b=Int)) in A(a=1, b=2)", a_and_b),
        (
          "let t : (a=(a=Int, Int)) = (a=1, 2) in t",
          ["Expecting a tuple of 1 element but got 2 elements"],
        ),
      ],
    ),
    refused(
      "A pattern's annotation expects the label too",
      [
        ("let (t : (c=(a=Int, b=Int))) = (a=1, b=2) in t.c", a_and_b),
        (
          "let f = fun (t : (c=(a=Int, b=Int))) -> t.c in f(a=1, b=2)",
          a_and_b,
        ),
        (
          "let f = fun ((c=p), z : Int) : ((c=(a=Int, b=Int)), Int) -> p in f((a=1, b=2), 3)",
          a_and_b,
        ),
      ],
    ),
    refused(
      "A literal in a branch or at the end of a let",
      [
        (y ++ "case 1 | 1 => (a=1, b=2) | _ => (3, 4) end in y.c", a_and_b),
        (
          "let x : Any = (a=1, b=2) in "
          ++ y
          ++ "if true then x else (a=3, b=4) in y.c",
          a_and_b,
        ),
        (y ++ "let z = 1 in (a=z, b=2) in y.c", a_and_b),
        (y ++ "(let z = 1 in z; (a=z, b=2)) in y.c", a_and_b),
      ],
    ),
    test_case("Other expressions already have a type", `Quick, () =>
      List.iter(
        [
          "let x = (a=1, b=2) in " ++ y ++ "x in y.c",
          "let x = (a=1, b=2) in " ++ f ++ "f(x)",
          "let g = fun z -> (a=z, b=2) in " ++ f ++ "f(g(1))",
          f ++ "f(((a=1, b=2) : (a=Int, b=Int)))",
          f ++ "f((a=1) ... (b=2))",
          "let x = (a=1, b=2) in "
          ++ y
          ++ "case 1 | 1 => x | _ => (3, 4) end in y.c",
        ],
        ~f=src =>
        check(bool, src, false, List.is_empty(fst(outcome(src))))
      )
    ),
    accepted(
      "A literal without labels can supply the field",
      [
        ("let t : (a=Int) = 1 in t", "(a=1)"),
        (y ++ "(1, 2) in y.c", a_b),
        (f ++ "f(1, 2)", a_b),
      ],
    ),
    accepted(
      "A literal with the label expected is that tuple",
      [
        (y ++ "(c=(a=1, b=2)) in y.c", a_b),
        (f ++ "f(c=(1, 2))", a_b),
        ("let t : (a=(a=Int)) = (a=1) in t", "(a=(a=1))"),
        ("let t : (a=Int) = if false then (a=1) else 2 in t", "(a=2)"),
      ],
    ),
    /* `_` says that an entry has no label, so (_=1) has none, as (1, 2) has
       none; a hole may yet be filled with `_`. */
    accepted(
      "A literal without a name for a label is put into the tuple",
      [
        ("let t : (a=(_=Int)) = (_=1) in t", "(a=(_=1))"),
        ("let t : (a=(Int, Int)) = (_=1, 2) in t.a", "(1, 2)"),
        (
          "let t : (a=(?=Int, Int)) = (?=1, 2) in t.a.b",
          "((?=1, 2):(?=Int, Int)).b",
        ),
      ],
    ),
  ]
  @ law(
      "A literal is refused exactly if its labels do not fit",
      refused_if_labels_do_not_fit,
    )
  @ law(
      ~quick=12,
      ~print=pattern_program,
      "So is a pattern",
      pattern_refused_if_labels_do_not_fit,
    )
  @ [
    Test_LabelMarks.marked(
      "The label of a pattern where another is expected",
      "let (⟦b⟧=x) : (a=(b=Int)) = (a=(b=1)) in x",
      unexpected("b", "a"),
    ),
    gives(
      "A pattern is refused, and matches as if the label were around it",
      [
        (
          "let f : (a=(b=Int)) -> Int = fun (b=x) -> x in f(a=(b=1))",
          [unexpected("b", "a")],
          "1",
        ),
        (
          "let f : (c=(a=Int, b=Int)) -> Int = fun (a=x, b=y) -> x - y in f(c=(5, 3))",
          a_and_b,
          "2",
        ),
        ("case (a=(b=1)) | (b=x) => x end", [unexpected("b", "a")], "1"),
        (
          "let f : (a=(a=Int, Int)) -> Int = fun (a=x, y) -> x - y in f(a=(5, 3))",
          ["Expecting a tuple of 1 element but got 2 elements"],
          "2",
        ),
      ],
    ),
    accepted(
      "Any other pattern is put into the tuple",
      [
        ("let f : (a=(b=Int)) -> Int = fun x -> x.a.b in f(a=(b=1))", "1"),
        (
          "let f : (a=(Int, Int)) -> Int = fun (x, y) -> x - y in f(a=(5, 3))",
          "2",
        ),
        ("let f : (a=(_=Int)) -> Int = fun (_=x) -> x in f(a=(_=1))", "1"),
        ("let f : (a=Int) -> Int = fun (a=x) -> x in f(1)", "1"),
      ],
    ),
  ]
  @ law("A variable cannot supply a missing field", rejected_by_name),
);
