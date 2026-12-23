/* Which expressions are put into a tuple of one label where one is expected.
   A tuple literal with labels of its own is not: its labels are read as they
   are written. Any other expression is, whatever labels its value has. */
open Alcotest;
open Language;
open Test_Statics_Prelude;
module Gen = QCheck.Gen;

/* The errors and the result of a program, which runs also with errors */
let outcome = (src: string): (list(string), string) => {
  let (map, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(src),
    );
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  (
    List.sort(messages(map), ~compare=String.compare),
    Test_LabelSoundness.show(result),
  );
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
  let* field =
    oneof_list([
      (ty, written(entries)),
      ("(e=" ++ ty ++ ")", "(e=" ++ written(entries) ++ ")"),
      ("?", written(entries)),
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

/* A literal with a name for a label is refused, unless it is the one entry
   that is expected. The value has the type of the field, so there is no other
   error, and it runs as if the label were written around it. */
let refused_if_labels_do_not_fit = (literal): bool => {
  let { entries, label, field, _ } = literal;
  let src = print(literal);
  let (errors, result) = outcome(src);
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
  if (!List.equal(String.equal, errors, expected)) {
    QCheck.Test.fail_reportf(
      "`%s` has the errors [%s], not [%s]",
      src,
      String.concat(~sep="; ", errors),
      String.concat(~sep="; ", expected),
    );
  };
  let as_field = "(" ++ label ++ "=" ++ snd(field) ++ ")";
  if (!fits && !String.equal(result, as_field)) {
    QCheck.Test.fail_reportf("`%s` gives %s, not %s", src, result, as_field);
  };
  true;
};

/* The same value through a variable is put into the tuple whatever its labels
   are, unless it has the one that is expected. */
let accepted_by_name = (literal): bool => {
  let { entries, label, field, _ } = literal;
  let src =
    "let x = " ++ written(entries) ++ " in " ++ program(literal, "x");
  let as_field = "(" ++ label ++ "=" ++ snd(field) ++ ")";
  switch (entries) {
  | [(l, _)] when String.equal(l, label ++ "=") => true
  | _ =>
    let (errors, result) = outcome(src);
    List.is_empty(errors)
    && String.equal(result, as_field)
    || QCheck.Test.fail_reportf(
         "`%s` gives %s, not %s, with the errors [%s]",
         src,
         result,
         as_field,
         String.concat(~sep="; ", errors),
       );
  };
};

let law = (name, holds) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(~name, ~count=300, QCheck.make(~print, literal), holds),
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
    gives(
      "A literal is refused, and runs as if the label were around it",
      [
        (
          "let t : (a=(b=Int)) = (b=1) in t.a.b",
          [unexpected("b", "a")],
          "1",
        ),
        (f ++ "f(a=1, b=2)", a_and_b, a_b),
        (f ++ "f((a=1, b=2))", a_and_b, a_b),
        (f ++ "(a=1, b=2) |> f", a_and_b, a_b),
        (y ++ a_b ++ " in y.c", a_and_b, a_b),
        (y ++ "((a=1, b=2)) in y.c", a_and_b, a_b),
        (a_b ++ " : (c=(a=Int, b=Int))", a_and_b, "(c=(a=1, b=2))"),
        (
          "type T = +A(c=(a=Int, b=Int)) in A(a=1, b=2)",
          a_and_b,
          "A(c=(a=1, b=2))",
        ),
        (
          "let t : (a=(a=Int, Int)) = (a=1, 2) in t",
          ["Expecting a tuple of 1 element but got 2 elements"],
          "(a=(a=1, 2))",
        ),
      ],
    ),
    gives(
      "A pattern's annotation expects the label too",
      [
        ("let (t : (c=(a=Int, b=Int))) = (a=1, b=2) in t.c", a_and_b, a_b),
        (
          "let f = fun (t : (c=(a=Int, b=Int))) -> t.c in f(a=1, b=2)",
          a_and_b,
          a_b,
        ),
        (
          "let f = fun ((c=p), z : Int) : ((c=(a=Int, b=Int)), Int) -> p in f((a=1, b=2), 3)",
          a_and_b,
          a_b,
        ),
      ],
    ),
    /* Each branch by itself: only the literal is refused. */
    gives(
      "A literal in a branch, or at the end of a let",
      [
        (
          y ++ "case 1 | 1 => (a=1, b=2) | _ => (3, 4) end in y.c",
          a_and_b,
          a_b,
        ),
        (
          "let x = (a=1, b=2) in "
          ++ y
          ++ "case 2 | 1 => (a=3, b=4) | _ => x end in y.c",
          a_and_b,
          a_b,
        ),
        (
          "let x : ? = (a=1, b=2) in "
          ++ y
          ++ "if true then x else (a=3, b=4) in y.c",
          a_and_b,
          a_b,
        ),
        (y ++ "let z = 1 in (a=z, b=2) in y.c", a_and_b, a_b),
        (y ++ "(let z = 1 in z; (a=z, b=2)) in y.c", a_and_b, a_b),
      ],
    ),
    accepted(
      "Any other expression is put into the tuple",
      [
        ("let x = (a=1, b=2) in " ++ y ++ "x in y.c", a_b),
        ("let x = (a=1, b=2) in " ++ f ++ "f(x)", a_b),
        ("let g = fun z -> (a=z, b=2) in " ++ f ++ "f(g(1))", a_b),
        (f ++ "f(((a=1, b=2) : (a=Int, b=Int)))", a_b),
        (f ++ "f((a=1) ... (b=2))", a_b),
        (
          "let x = (a=1, b=2) in "
          ++ y
          ++ "case 1 | 1 => x | _ => (3, 4) end in y.c",
          a_b,
        ),
        ("let x : ? = (b=1) in let t : (a=(b=Int)) = x in t", "(a=(b=1))"),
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
        ("let t : (a=(Int, Int)) = (_=1, 2) in t.a", "(_=1, 2)"),
        (
          "let t : (a=(?=Int, Int)) = (?=1, 2) in t.a.b",
          "((?=1, 2):(?=Int, Int)).b",
        ),
      ],
    ),
    law(
      "A literal is refused exactly if its labels do not fit",
      refused_if_labels_do_not_fit,
    ),
    law("The same value with a name is accepted", accepted_by_name),
  ],
);
