/* A value with labels of its own never takes another label around it.
   This applies to the literal, to a value given a name and to casts at ?. */
open Alcotest;
open Language;
open Test_Statics_Prelude;
module Gen = QCheck.Gen;

let parse_exp = AtOnce.exp;

/* The errors and the result of a program, which runs also with errors */
let evaluate = (src: string): (list(string), Exp.t) => {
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
  let (errors, result) = evaluate(src);
  (errors, Test_LabelSoundness.show(result));
};

/* A failed check may leave casts around the tuple. Compare the value at
   the cast, including its labels, without relying on the printed type. */
let rec under_cast = (e: Exp.t) =>
  switch (Exp.strip_wrappers(e).term) {
  | Asc(v, _) => under_cast(v)
  | _ => e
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

/* Check a refused literal both statically and at the cast where it
   stops. The value underneath must still be the given tuple. */
let check_entries = (~named, literal, src, ~result as expected_result) => {
  let (errors, v) = evaluate(src);
  let (fits, expected) = label_errors(literal);
  let refused = !List.is_empty(expected);
  if (named
        ? Bool.equal(refused, List.is_empty(errors))
        : !List.equal(String.equal, errors, expected)) {
    QCheck.Test.fail_reportf(
      "`%s` has the errors [%s], expected [%s]",
      src,
      String.concat(~sep="; ", errors),
      String.concat(~sep="; ", expected),
    );
  };
  let result = Test_LabelSoundness.show(v);
  if (!fits) {
    let correct =
      if (refused) {
        let original = snd(evaluate(written(literal.entries)));
        Test_LabelSoundness.shows_why(v)
        && Alcotest.equal(
             Test_Evaluator_Prelude.testable_exp(),
             original,
             under_cast(v),
           );
      } else {
        String.equal(result, expected_result);
      };
    if (!correct) {
      QCheck.Test.fail_reportf("`%s` gives %s", src, result);
    };
  };
  true;
};
let as_field = ({ label, field, _ }) =>
  "(" ++ label ++ "=" ++ snd(field) ++ ")";
let refused_if_labels_do_not_fit = literal =>
  check_entries(
    ~named=false,
    literal,
    print(literal),
    ~result=as_field(literal),
  );

/* The same of a pattern that is written as the literal is, for a function's
   parameter: each variable gets its value. */
let pattern_program = ({ entries, label, field, _ } as literal) => {
  let vars = List.mapi(entries, ~f=(i, _) => "p" ++ Int.to_string(i));
  Printf.sprintf(
    "let f : (%s=%s) -> ? = fun %s -> [%s] in f%s",
    label,
    fst(field),
    written(List.map2_exn(entries, vars, ~f=((l, _), var) => (l, var))),
    String.concat(~sep=", ", vars),
    as_field(literal),
  );
};
let pattern_refused_if_labels_do_not_fit = ({ entries, _ } as literal) => {
  let src = pattern_program(literal);
  let (errors, result) = outcome(src);
  let (fits, expected) = label_errors(literal);
  let values =
    "[" ++ String.concat(~sep=", ", List.map(entries, ~f=snd)) ++ "]";
  List.equal(String.equal, errors, expected)
  && (fits || String.equal(result, values))
  || QCheck.Test.fail_reportf(
       "`%s` gives %s with [%s]",
       src,
       result,
       String.concat(~sep="; ", errors),
     );
};

let by_name = literal =>
  "let x = " ++ written(literal.entries) ++ " in " ++ program(literal, "x");
let refused_also_by_name = literal => {
  let (fits, _) = label_errors(literal);
  /* A tuple with the right label is checked field by field as a
     literal. Its value already has its field type when named. */
  fits
  || check_entries(
       ~named=true,
       literal,
       by_name(literal),
       ~result=as_field(literal),
     );
};

let law = (~print=print, name, holds) =>
  QuickAndSlow.law(
    ~quick=75,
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
    test_case(
      "A wrong label leaves the value intact under a failed cast",
      `Quick,
      () => {
        let refused = (src, labels) => {
          let (errors, v) = evaluate(src);
          check(list(string), src, labels, errors);
          check(
            bool,
            src ++ " gives " ++ Test_LabelSoundness.show(v),
            true,
            Test_LabelSoundness.shows_why(v),
          );
        };
        List.iter(
          [
            "let t : (a=(b=Int)) = (b=1) in t.a.b",
            "let t : (a=(b=Int)) = (b=1) in t",
          ],
          ~f=src =>
          refused(src, [unexpected("b", "a")])
        );
        List.iter(
          [
            f ++ "f(a=1, b=2)",
            f ++ "f((a=1, b=2))",
            f ++ "(a=1, b=2) |> f",
            y ++ a_b ++ " in y.c",
            y ++ "((a=1, b=2)) in y.c",
            a_b ++ " : (c=(a=Int, b=Int))",
            "type T = +A(c=(a=Int, b=Int)) in A(a=1, b=2)",
            "let (t : (c=(a=Int, b=Int))) = (a=1, b=2) in t.c",
            "let f = fun (t : (c=(a=Int, b=Int))) -> t.c in f(a=1, b=2)",
            "let f = fun ((c=p), z : Int) : ((c=(a=Int, b=Int)), Int) -> p in f((a=1, b=2), 3)",
            y ++ "case 1 | 1 => (a=1, b=2) | _ => (3, 4) end in y.c",
            y ++ "let z = 1 in (a=z, b=2) in y.c",
            y ++ "(let z = 1 in z; (a=z, b=2)) in y.c",
          ],
          ~f=src =>
          refused(src, a_and_b)
        );
        refused(
          "let t : (a=(a=Int, Int)) = (a=1, 2) in t",
          ["Expecting a tuple of 1 element but got 2 elements"],
        );
      },
    ),
    test_case(
      "Labels survive variables, calls, extension, branches and casts",
      `Quick,
      () => {
        let check_value = (~hidden=false, expr) => {
          let src = "let x = (a=1, b=2) in " ++ y ++ expr ++ " in y";
          let (errors, v) = evaluate(src);
          check(bool, src, hidden, List.is_empty(errors));
          check(bool, src, true, Test_LabelSoundness.shows_why(v));
          check(string, src, a_b, Test_LabelSoundness.show(under_cast(v)));
        };
        List.iter(
          [
            "x",
            "(fun z -> (a=z, b=2))(1)",
            "(x : (a=Int, b=Int))",
            "((a=1) ... (b=2))",
            "(case 1 | 1 => x | _ => (3, 4) end)",
            "if false then (a=3, b=4) else x",
          ],
          ~f=expr =>
          check_value(expr)
        );
        List.iter(
          ["(x : ?)", "(x : (?, ?))"],
          ~f=check_value(~hidden=true),
        );
        let fn = "let f : a -> (c=a) = fun p -> p in ";
        List.iter(["f(x)", "f@<(a=Int, b=Int)>(x)"], ~f=call =>
          check_value("(" ++ fn ++ call ++ ")")
        );
      },
    ),
    gives(
      "An existing field must be supplied explicitly",
      [
        (
          "let p = (a=1) in p : (b=?)",
          [unexpected("a", "b")],
          "(a=1):(b=?)",
        ),
        (
          "let x : ? = (b=1) in let t : (a=(b=Int)) = x in t",
          [],
          "(b=1):(a=(b=Int))",
        ),
        (
          "let x = (b=1) in let t : (a=(b=Int)) = (a=x) in t",
          [],
          "(a=(b=1))",
        ),
      ],
    ),
    accepted(
      "An unlabeled value takes the missing label",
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
  @ law(
      ~print=by_name,
      "The same rule holds of a named tuple",
      refused_also_by_name,
    ),
);
