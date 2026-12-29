open Alcotest;
open Haz3lcore;

/* Form labels that are a proper prefix of another form's label: the forms
   Segment.remold_tile can re-form an incomplete tile into. */
let prefix_forms = (): list(string) => {
  let labels =
    Form.forms
    |> List.map(~f=((_, def: Form.def)) => def.label)
    |> List.dedup_and_sort(~compare=List.compare(String.compare));
  let rec prefixes = (label: FormLabel.t): list(FormLabel.t) =>
    switch (List.rev(label)) {
    | []
    | [_] => []
    | [_, ...rest] =>
      let shorter = List.rev(rest);
      [shorter, ...prefixes(shorter)];
    };
  labels
  |> List.concat_map(~f=label =>
       prefixes(label)
       |> List.filter(~f=prefix =>
            !List.is_empty(Form.compound_defs(prefix))
          )
       |> List.map(~f=prefix =>
            String.concat(~sep=" ", label)
            ++ " -> "
            ++ String.concat(~sep=" ", prefix)
          )
     )
  |> List.dedup_and_sort(~compare=String.compare);
};

let tests = (
  "Form",
  [
    test_case(
      "the only forms a shorter form spells are the module and signature items",
      `Quick,
      () =>
      check(
        testable(Fmt.(list(string)), List.equal(String.equal)),
        "form labels that are prefixes of another form's label",
        [
          "let = -> let",
          "let = in -> let",
          "let = in -> let =",
          "module = -> module",
          "module = in -> module",
          "module = in -> module =",
          "type = in -> type =",
        ],
        prefix_forms(),
      )
    ),
    test_case(
      "atomic_classes separates variables, literals, constructors and wildcards sharing a mold",
      `Quick,
      () => {
        let exp_mold = Mold.mk_op(Exp, []);
        let pat_mold = Mold.mk_op(Pat, []);
        let classes = (tok, m) => Form.atomic_classes(tok, m);
        check(
          bool,
          "var and int share mold but differ in atomic_classes",
          true,
          !Poly.equal(classes("x", exp_mold), classes("1", exp_mold)),
        );
        check(
          bool,
          "var and constructor differ in atomic_classes",
          true,
          !Poly.equal(classes("x", exp_mold), classes("Foo", exp_mold)),
        );
        check(
          bool,
          "var and wildcard differ in pat mold",
          true,
          !Poly.equal(classes("x", pat_mold), classes("_", pat_mold)),
        );
        check(
          bool,
          "two lowercase vars have identical atomic_classes",
          true,
          Poly.equal(classes("x", exp_mold), classes("y", exp_mold)),
        );
      },
    ),
  ],
);
