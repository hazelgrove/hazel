open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* A call with the wrong input shape remains unapplied, including
   when the argument went through ?. */
let stays_unapplied = (builtin, src) =>
  test_case(src, `Quick, () =>
    switch (parse_and_evaluate(src).term) {
    | Ap(_, { term: BuiltinFun(name), _ }, _)
        when String.equal(name, builtin) =>
      ()
    | _ => fail("the builtin was applied")
    }
  );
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
          parse_exp({|group_by_label([(l="a", j=1, k=true)], l).a|})
          |> StandaloneProgram.statics_and_elab;
        check(
          option(testable(Fmt.using(Typ.show, Fmt.string), Typ.equal)),
          "element type",
          Some(
            IdTagged.FreshGrammar.Typ.(
              prod_entries([labeled("j", int()), labeled("k", bool())])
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
    test_case(
      "Selected functions keep their recursive scope",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "2",
          "let (a=f,b=g)=(a=fun x -> g(x), b=fun y -> y).(a,b) in f(2)",
        );
        parse_and_evaluate_test(
          "1",
          "let f=(a=fun x -> if x==0 then 1 else f(x-1)).(a).a in f(1)",
        );
        parse_and_evaluate_test(
          "2",
          "let (a=f,b=g)=(inner=(a=fun x -> g(x), b=fun y -> y)).inner.(a,b) in f(2)",
        );
      },
    ),
    test_case("A local function can shadow a label builtin", `Quick, () =>
      List.iter(Language.CustomStatics.label_builtins, ~f=name =>
        parse_and_evaluate_test(
          "3",
          Printf.sprintf(
            "let %s = fun (x, y) -> x + y in let a = 1 in %s(2, a)",
            name,
            name,
          ),
        )
      )
    ),
    test_case(
      "A label takes precedence over a variable at a builtin", `Quick, () =>
      List.iter(
        ["omit_labels", "(omit_labels)", "^^fold(omit_labels)"], ~f=head =>
        parse_and_evaluate_test(
          "(b=2)",
          "let a = 1 in " ++ head ++ "((a=1, b=2), a)",
        )
      )
    ),
    test_case(
      "An earlier cell can shadow a label builtin",
      `Quick,
      () => {
        let cell = AtOnce.zipper("let a=1 in omit_labels(2,a)");
        let before = parse_exp("let omit_labels=fun (x,y) -> x+y in ()");
        let run = stitch =>
          Haz3lcore.CachedStatics.init(
            ~settings=CoreSettings.on,
            ~is_dynamic_term=false,
            ~stitch,
            ~root=Exp,
            cell,
          );
        let bound = run(Web.EditorUtil.append_exp(before, _));
        check(int, "no errors", 0, List.length(bound.error_ids));
        check(dhexp_typ, "sum", parse_exp("3"), evaluate(bound.elaborated));
        check(
          bool,
          "the builtin rejects the same receiver",
          true,
          !List.is_empty(run(Fn.id).error_ids),
        );
      },
    ),
    test_case("A module member shadows the builtin in later items", `Quick, () =>
      parse_and_evaluate_test(
        "3",
        "{let omit_labels = fun (x,y) -> x+y; let a=1; let result=omit_labels(2,a)}.result",
      )
    ),
    stays_unapplied("project_labels", "project_labels((a=1), _)"),
    stays_unapplied("omit_labels", "omit_labels((a=1), _)"),
    stays_unapplied("group_by_label", {|group_by_label([(a="x")], _)|}),
    stays_unapplied(
      "project_labels",
      {|let m : ? = {let a = 1; let b = 2} in project_labels(m, a)|},
    ),
    stays_unapplied(
      "omit_labels",
      {|let m : ? = {let a = 1; let b = 2} in omit_labels(m, b)|},
    ),
    stays_unapplied(
      "group_by_label",
      {|group_by_label(table=[(a="x", b=1)], key=a)|},
    ),
    test_case(
      "fst and snd give an entry's value, whatever its label", `Quick, () =>
      List.iter(
        [
          ("1", "let t = (a=1, b=2) in fst(t)"),
          ("2", "let t = (a=1, b=2) in snd(t)"),
          ("1", "fst((?=1, 2))"),
          ("2", "(_=1, b=2) |> snd"),
          ("[1]", "map([(a=1, b=2)], fst)"),
        ],
        ~f=((expected, program)) =>
        parse_and_evaluate_test(expected, program)
      )
    ),
    stays_unapplied("string_concat", {|string_concat(("a", b="c"))|}),
    stays_unapplied("from_lvs", {|from_lvs([(label=1, value=3)])|}),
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
        {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], l)|},
        parse_exp({|a=[(j=1, 3)], b=[(j=2, 9)], c=[(j=3, 9)]|}),
        parse_and_evaluate(
          {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], l)|},
        ),
      )
    ),
    test_case("Projection of pivoted list of labeled tuples", `Quick, () =>
      check(
        dhexp_typ,
        {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], l).a|},
        parse_exp({|[(j=1, 3)]|}),
        parse_and_evaluate(
          {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], l).a|},
        ),
      )
    ),
    test_case(
      "Nested projection of pivoted list of labeled tuples", `Quick, () =>
      check(
        dhexp_typ,
        {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], l)|},
        parse_exp({|[1]|}),
        parse_and_evaluate(
          {|group_by_label([(l="a", j=1, 3), (l="b", j=2, 9), (l="c", j=3, 9)], l).a.j|},
        ),
      )
    ),
    test_case("Pivoting list bound to variable", `Quick, () =>
      check(
        dhexp_typ,
        {|let i = [(l="a", j=1, 3)] in group_by_label(i, l).a|},
        parse_exp({|[(j=1, 3)]|}),
        parse_and_evaluate(
          {|let i = [(l="a", j=1, 3)] in group_by_label(i, l).a|},
        ),
      )
    ),
    test_case(
      "pivoted list of labeled tuples with multiple entries", `Quick, () =>
      check(
        dhexp_typ,
        {|group_by_label([(l="a", 1, true), (l="b", 2, true), (l="c", 3, true), (l="a", 4, true)], l)|},
        parse_exp(
          {|(a=[(1, true), (4, true)], b=[(2, true)], c=[(3, true)])|},
        ),
        parse_and_evaluate(
          {|group_by_label([(l="a", 1, true), (l="b", 2, true), (l="c", 3, true), (l="a", 4, true)], l)|},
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
    test_case("from_lvs gives each entry's = its own id", `Quick, () =>
      switch (
        parse_and_evaluate(
          {|from_lvs([(label="col1", value=3), (label="col2", value=true)])|},
        ).
          term
      ) {
      | Tuple(entries) =>
        let ids = TupleEntry.eq_ids(entries);
        check(
          Alcotest.bool,
          "no = id is invalid",
          false,
          List.mem(ids, Id.invalid, ~equal=Id.equal),
        );
        check(
          Alcotest.int,
          "the = ids are distinct",
          List.length(ids),
          List.length(List.dedup_and_sort(ids, ~compare=Id.compare)),
        );
      | _ => fail("from_lvs did not build a tuple")
      }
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
                list_lit(
                  ~ty=IdTagged.FreshGrammar.Typ.unknown(Internal),
                  [
                    asc(
                      tuple_entries([labeled("x", int(1))]),
                      Typ.(
                        prod_entries([
                          labeled("label", string()),
                          labeled("value", unknown(Internal)),
                        ])
                      ),
                    ),
                  ],
                ),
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
        let program = {|project_labels((a=1, b=2), a)|};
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
        let program = {|omit_labels((a=1, b=2, c=3, 4), a, c)|};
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
        let program = {|omit_labels((a=1, 2), a)|};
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
    test_case(
      "Group by label to rows of an unlabeled singleton",
      `Quick,
      () => {
        let program = {|group_by_label([(k="a", 1)], k)|};
        check(
          dhexp_typ,
          program,
          parse_exp({|(a=[(_=1)])|}),
          parse_and_evaluate(program),
        );
      },
    ),
    /* a labeled deferral fills in a labeled argument */
    test_case(
      "A partial application with a labeled deferral fills its label",
      `Quick,
      () =>
      List.iter(
        [
          ({|to_lvs(a=_)(1)|}, {|[(label="a", value=1)]|}),
          ({|omit_all_labels(a=_)(1)|}, {|(_=1)|}),
        ],
        ~f=((program, expected)) =>
        check(
          dhexp_typ,
          program,
          parse_exp(expected),
          parse_and_evaluate(program),
        )
      )
    ),
    test_case("A stray _ in a tuple is a hole", `Quick, () =>
      parse_and_evaluate_test("(a=?)", "omit_labels((a=_, b=2), b)")
    ),
    test_case(
      "Partial application evaluates its argument's elaboration",
      `Quick,
      () => {
        /* `g(2)` stands for `g(x=2)`, which only the elaboration says. */
        let program = {|let g = fun (x=v) -> v + 1 in
let f = omit_labels(_, b) in f((a=g(2), b=1))|};
        check(
          dhexp_typ,
          program,
          parse_and_evaluate({|(a=3)|}),
          parse_and_evaluate(program),
        );
      },
    ),
    test_case(
      "A projection keeps names in request order",
      `Quick,
      () => {
        parse_and_evaluate_test("(b=2, a=1)", "(a=1,b=2,c=3).(b,a)");
        parse_and_evaluate_test("(a=1)", "(a=1,b=2).(a)");
        parse_and_evaluate_test(
          "(`two words`=1)",
          "(`two words`=1,b=2).(`two words`)",
        );
        parse_and_evaluate_test(
          "(b=2)",
          "omit_labels((`two words`=1,b=2), `two words`)",
        );
        parse_and_evaluate_test("2", "(a=1,b=2).(missing,b).b");
        parse_and_evaluate_test(
          "1",
          "let f = fun x -> (u=x) in f((a=1,b=2)).u.(b,a).a",
        );
        parse_and_evaluate_test(
          "[(b=2, a=1), (b=4, a=3)]",
          "[(a=1,b=2),(a=3,b=4)].(b,a)",
        );
        parse_and_evaluate_test("(a=1, b=2)", "((1,2):(a=Int,b=Int)).(a,b)");
        parse_and_evaluate_test(
          "[(b=2)]",
          "map([(a=1,b=2)], omit_labels(_, a))",
        );
      },
    ),
    /* Module dot projection tests are in Test_Evaluator_Modules */
  ]
  @ DeclaredTypes.tests,
);
