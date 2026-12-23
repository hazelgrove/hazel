open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* The value `src` evaluates to re-checks at a type at least as precise as
   the program's. */
let keeps_its_type = (src: string) => {
  let uexp = parse_exp(src);
  let (statics, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
  let ty = elaborated_type(statics, uexp);
  let result = evaluate(elab);
  let (statics', _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), result);
  check(
    bool,
    src ++ ": the value keeps the program's type",
    true,
    switch (Statics.Map.ty_of(Exp.rep_id(result), statics')) {
    | Some(ty') => Typ.is_more_precise(Ctx.empty, ty', ty)
    | None => false
    },
  );
};

/* A tuple operation's result keeps the type the program declares. */
module DeclaredTypes = {
  open Alcotest;

  let tests = [
    test_case("to_lvs of an empty tuple keeps its declared type", `Quick, () =>
      keeps_its_type("to_lvs(())")
    ),
    test_case(
      "A group of group_by_label carries the type of the other entries",
      `Quick,
      () => {
        let (_, elab) =
          parse_exp({|group_by_label([(l="a", j=1, k=true)], `l`).a|})
          |> StandaloneProgram.statics_and_elab;
        check(
          option(testable(Fmt.using(Typ.show, Fmt.string), Typ.equal)),
          "element type",
          Some(
            IdTagged.FreshGrammar.Typ.(
              prod([
                tup_label(label("j"), int()),
                tup_label(label("k"), bool()),
              ])
            ),
          ),
          switch (evaluate(elab).term) {
          | ListLit(([_], ty)) => Some(ty)
          /* Intentionally a wildcard: the group is a list of one, so any
             other form fails. */
          | _ => None
          },
        );
      },
    ),
  ];
};

let tests = (
  "Evaluator.BuiltinsTupleOperations",
  [
    test_case("Projection from list of labeled tuples", `Quick, () =>
      check(
        dhexp_typ,
        "[1, 2]",
        parse_exp("[1, 2]"),
        parse_and_evaluate({|[(a=1, b=false), (a=2, b=true)].a|}),
      )
    ),
    test_case("Primitive pivot of list of labeled tuple", `Quick, () =>
      check(
        dhexp_typ,
        {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], `l`)|},
        parse_exp({|a=[(j=1, 3)], b=[(j=2, 9)], c=[(j=3, 9)]|}),
        parse_and_evaluate(
          {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], `l`)|},
        ),
      )
    ),
    test_case("Projection of pivoted list of labeled tuples", `Quick, () =>
      check(
        dhexp_typ,
        {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], `l`).a|},
        parse_exp({|[(j=1, 3)]|}),
        parse_and_evaluate(
          {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], `l`).a|},
        ),
      )
    ),
    test_case(
      "Nested projection of pivoted list of labeled tuples", `Quick, () =>
      check(
        dhexp_typ,
        {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], `l`)|},
        parse_exp({|[1]|}),
        parse_and_evaluate(
          {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], `l`).a.j|},
        ),
      )
    ),
    test_case("Pivoting list bound to variable", `Quick, () =>
      check(
        dhexp_typ,
        {|let i = [(l="a", j=1, 3)] in group_by_label(i, `l`).a|},
        parse_exp({|[(j=1, 3)]|}),
        parse_and_evaluate(
          {|let i = [(l="a", j=1, 3)] in group_by_label(i, `l`).a|},
        ),
      )
    ),
    test_case(
      "pivoted list of labeled tuples with multiple entries", `Quick, () =>
      check(
        dhexp_typ,
        {|group_by_label([(l="a", 1, true), (l="b", 2, true), (l="c", 3, true), (l="a", 4, true)], `l`)|},
        parse_exp(
          {|(a=[(1, true), (4, true)], b=[(2, true)], c=[(3, true)])|},
        ),
        parse_and_evaluate(
          {|group_by_label([(l="a", 1, true), (l="b", 2, true), (l="c", 3, true), (l="a", 4, true)], `l`)|},
        ),
      )
    ),
    test_case("lvs labeled tuple with multiple entries", `Quick, () =>
      check(
        dhexp_typ,
        {|to_lvs(quiz1=12, quiz2=8, quiz3=9, quiz4=77)|},
        parse_exp(
          {|[(label="quiz1", value=12),
             (label="quiz2", value=8),
             (label="quiz3", value=9),
             (label="quiz4", value=77)]|},
        ),
        parse_and_evaluate({|to_lvs(quiz1=12, quiz2=8, quiz3=9, quiz4=77)|}),
      )
    ),
    test_case(
      "Intermediate cast doesn't break evaluation",
      `Quick,
      () => {
        /* Tuple labels [r] and [l] are used here (rather than [var]/[val])
           because [val] is a reserved keyword introduced by derivation mode. */
        let program = {|let (r=a, l=b) = (r="get_acne", l=true) : ? in b|};

        check(
          dhexp_typ,
          program,
          parse_exp({|true|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "Minimized to_lvs",
      `Quick,
      () => {
        let program = {|case to_lvs((a=true, b=false))
          | (x :: xs) => x
          | [] =>
        end|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(label="a", value=true)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "Projection of labeled values",
      `Quick,
      () => {
        let program = {|let filter = typfun a -> fun (pred :a -> Bool, xs : [a]) -> case xs
  | [] => []
  | (x :: xs) => (if pred(x) then [x] else []) @ filter@<a>(pred, xs)
end in

let jellyAnon : (get_acne=Bool, red=Bool, green=Bool) =
  (true, false, true) in

let lvs : [(label=String, value=Bool)] = to_lvs(jellyAnon) in

filter@<(label=String, value=Bool)>(fun a,b ->b, lvs).label|};
        check(
          dhexp_typ,
          program,
          parse_exp({|["get_acne", "green"]|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "From labeled values with singleton list of tuples",
      `Quick,
      () => {
        let program = {|from_lvs([(label="col", value=3)])|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(col=3)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "From labeled values with multiple entries",
      `Quick,
      () => {
        let program = {|from_lvs([(label="col1", value=3), (label="col2", value=true)])|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(col1=3, col2=true)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "From labeled values with empty list",
      `Quick,
      () => {
        let program = {|from_lvs([])|};
        check(
          dhexp_typ,
          program,
          parse_exp({|()|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "From labeled values with bad data",
      `Quick,
      () => {
        let program = {|from_lvs([(x=1)])|};
        check(
          dhexp_typ,
          program,
          IdTagged.FreshGrammar.(
            Exp.(
              ap(
                Forward,
                builtin_fun("from_lvs"),
                list_lit([
                  asc(
                    tuple([tup_label(label("x"), int(1))]),
                    Typ.(
                      prod([
                        tup_label(label("label"), string()),
                        tup_label(label("value"), unknown(Internal)),
                      ])
                    ),
                  ),
                ]),
              )
            )
          ),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "From labeled values with label holes",
      `Quick,
      () => {
        let program = {|from_lvs([(label="col1", value=3), (label="col2", value=true), (label=?, value=5)])|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(col1=3, col2=true, ?=5)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "Project labels to singleton",
      `Quick,
      () => {
        let program = {|project_labels((a=1, b=2), `a`)|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(_=1)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "Omit several labels keeps the rest",
      `Quick,
      () => {
        let program = {|omit_labels((a=1, b=2, c=3, 4), `a`, `c`)|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(b=2, 4)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "Omit labels to unlabeled singleton",
      `Quick,
      () => {
        let program = {|omit_labels((a=1, 2), `a`)|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(_=2)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "Omit all labels to singleton",
      `Quick,
      () => {
        let program = {|omit_all_labels((a=1))|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(_=1)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    /* Module dot projection tests are in Test_Evaluator_Modules */
  ]
  @ DeclaredTypes.tests,
);
