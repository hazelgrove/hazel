open Alcotest;
open Language;
open Test_Statics_Prelude;
module T = IdTagged.FreshGrammar.Typ;
module TP = IdTagged.FreshGrammar.TPat;

/* Typed, not read at once: AtOnce reads the binder `?` of a `poly` as a hole
   left open, which a message prints as nothing. */
let parse_exp = (text: string): Exp.t =>
  switch (Haz3lcore.Parser.to_term(text, ~root=Exp)) {
  | Some(exp) => exp
  | None => fail("Failed to parse expression: " ++ text)
  };

/* The message of each of a node's marks, not only of its highest, which is
   the one shown to the user: a mark repeated on a node, or hidden behind
   another, is listed too. */
let messages_of = (info: Info.t): list(string) =>
  Info.marks_of(info)
  |> List.map(~f=mark => Haz3lcore.ErrorPrint.string_of_marks(info, [mark]));

let messages = (map: Statics.Map.t): list(string) =>
  marked(map)
  |> List.concat_map(~f=messages_of)
  |> List.sort(~compare=String.compare);

/* The messages of the marks, on nodes of any sort, are `expected`, in any
   order. */
let marked_with = (name, program, expected) =>
  test_case(name, `Quick, () =>
    check(
      list(string),
      "messages",
      List.sort(~compare=String.compare, expected),
      messages(statics(parse_exp(program))),
    )
  );

/* There is exactly one mark, and its message is `message`. */
let marked_once = (name, program, message) =>
  marked_with(name, program, [message]);

/* The marks, each shown by `show` from its node and message, are `expected`,
   in any order. */
let marked_shown = (name, program, ~show, expected) =>
  test_case(name, `Quick, () =>
    check(
      list(string),
      "messages",
      List.sort(~compare=String.compare, expected),
      marked(statics(parse_exp(program)))
      |> List.concat_map(~f=info =>
           List.map(messages_of(info), ~f=show(info))
         )
      |> List.sort(~compare=String.compare),
    )
  );

/* The marks, each shown as its node's sort and its message, are `expected`,
   in any order. */
let marks_by_sort =
  marked_shown(~show=(info: Info.t, message) =>
    Sort.show(Info.sort_of(info)) ++ ": " ++ message
  );

/* Exactly one mark is on a node, the type written `on`, and its message is
   `message`. The message alone does not say where the mark is: it reads the
   same on a part that does not fit as on the whole type around it. */
let one_mark_on_typ = (name, program, ~on, message) =>
  marked_shown(
    name,
    program,
    ~show=
      (info: Info.t, message) =>
        Sort.show(Info.sort_of(info))
        ++ " "
        ++ Haz3lcore.ErrorPrint.term_string_of(info)
        ++ ": "
        ++ message,
    ["Typ " ++ on ++ ": " ++ message],
  );

/* No node of any sort is marked. */
let unmarked = (name, program) => marked_with(name, program, []);

/* The syn type keeps the error the elab syn type has settled on ana. */
let types_of = (name, program, matches, ~syn, ~elab_syn) =>
  test_case(
    name,
    `Quick,
    () => {
      let map = statics(parse_exp(program));
      let info = info_where(map, matches);
      check(testable_typ, "syn_ty", syn, info.syn_ty);
      check(testable_typ, "elab_syn_ty", elab_syn, info.elab_syn_ty);
    },
  );

/* Each sub-expression's elaboration synthesizes the type recorded for it,
   with no expectation. */
let self_typed = (name, program) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(program);
      check(
        list(string),
        "sub-expressions whose elaboration synthesizes another type",
        [],
        Test_Statics_Properties.differing_subs(statics(exp), exp)
        |> List.map(~f=Test_Statics_Properties.show_syn_disagreement),
      );
    },
  );

let elab_ids = (map: Statics.Map.t): list(Id.t) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp({ elab_term, _ }) =>
      let ids = ref([]);
      let _ =
        Exp.map_term(
          ~f_exp=
            (cont, e) => {
              ids := IdTagged.ids(e) @ ids^;
              cont(e);
            },
          elab_term,
        );
      ids^ @ acc;
    | _ => acc
    }
  )
  |> List.dedup_and_sort(~compare=Id.compare);

/* The incremental evaluator caches by id, so syntax elaboration inserts
   must have the same ids on every run. */
let ids_stable = (name, program) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(program);
      check(
        list(string),
        "elaboration ids",
        elab_ids(statics(exp)) |> List.map(~f=Id.to_string),
        elab_ids(statics(exp)) |> List.map(~f=Id.to_string),
      );
    },
  );

/* `var`'s elaboration in `program` is ascribed with what it was expected to
   be. */
let ascribes_var = (name, program, var) =>
  test_case(
    name,
    `Quick,
    () => {
      let (_, elab) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp(program),
        );
      let ascribed = ref(false);
      let _ =
        Exp.map_term(
          ~f_exp=
            (cont, e) => {
              switch (e.term) {
              | Asc({ term: Var(v), _ }, _) when String.equal(v, var) =>
                ascribed := true
              | _ => ()
              };
              cont(e);
            },
          elab,
        );
      check(bool, "ascribed", true, ascribed^);
    },
  );

/* The constructor `ctr`'s elaboration in `program` is ascribed with what it
   was expected to be. */
let ascribes_constructor = (name, program, ctr) =>
  test_case(
    name,
    `Quick,
    () => {
      let (_, elab) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp(program),
        );
      let ascribed = ref(false);
      let _ =
        Exp.map_term(
          ~f_exp=
            (cont, e) => {
              switch (e.term) {
              | Asc({ term: Constructor(c, _), _ }, _)
                  when String.equal(c, ctr) =>
                ascribed := true
              | _ => ()
              };
              cont(e);
            },
          elab,
        );
      check(bool, "ascribed", true, ascribed^);
    },
  );

/* The elaboration of `exp` has `n` ascriptions. */
let ascriptions_exp = (name, exp, n) =>
  test_case(
    name,
    `Quick,
    () => {
      let (_, elab) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          Lazy.force(exp),
        );
      let count = ref(0);
      let _ =
        Exp.map_term(
          ~f_exp=
            (cont, e) => {
              switch (e.term) {
              | Asc(_) => count := count^ + 1
              | _ => ()
              };
              cont(e);
            },
          elab,
        );
      check(int, "ascriptions", n, count^);
    },
  );

/* The elaboration of `program` has `n` ascriptions. */
let ascriptions = (name, program, n) =>
  ascriptions_exp(name, lazy(parse_exp(program)), n);

/* [syn] refined by [ana], both resolved, as the types statics holds are. */
let refined = (ana: Typ.t, syn: Typ.t): Typ.t => {
  let ctx = Builtins.ctx_init(Some(Int));
  StaticsBase.refined_where_consistent(
    ctx,
    Typ.resolve_vars(ctx, ana),
    Typ.resolve_vars(ctx, syn),
  );
};

/* A binder that conflicts with what is expected in one part still takes
   what is expected of the others. */
let refines = (name, ~ana, ~syn, expected) =>
  test_case(name, `Quick, () =>
    check(testable_typ, "refined", expected, refined(ana, syn))
  );

/* As `refines`, with the types as written. This shows the order of a sum's
   constructors, which type equality ignores. */
let refines_written = (~speed_level=`Quick, name, ~ana, ~syn, expected) =>
  test_case(name, speed_level, () =>
    check(
      string,
      "refined",
      expected,
      refined(parse_typ(ana), parse_typ(syn)) |> Typ.pretty_print,
    )
  );

/* Writing `ann` where `ana` is expected marks one type: the part of `ann`
   that does not fit, written `on`. */
let misfit = (name, ~ana, ~ann, ~on, message) =>
  one_mark_on_typ(
    name,
    "type T = Int in let x : " ++ ana ++ " = (? : " ++ ann ++ ") in 1",
    ~on,
    message,
  );

let inconsistent = (~expected, ~got) =>
  "Expecting type " ++ expected ++ " but got inconsistent type " ++ got;

/* A form that differs from the Bool expected is marked whole, so the message
   names all of it, as `shown`. Its mark is on the type written `on`, which
   leaves out any parentheses around it. */
let misfit_whole = ((written, on, shown)) =>
  one_mark_on_typ(
    "A type of another form is marked whole: " ++ written,
    "type T = Int in let x : Bool = (? : " ++ written ++ ") in 1",
    ~on,
    inconsistent(~expected="Bool", ~got=shown),
  );

/* Statics puts only some marks on a type; the rest still print. */
let other_marks_on_a_typ =
  test_case(
    "A mark statics does not put on a type prints as a static error",
    `Quick,
    () => {
      let map = statics(parse_exp("let x : Int = 1 in x"));
      let info =
        Id.Map.data(map)
        |> List.find_exn(~f=(info: Info.t) =>
             switch (info) {
             | InfoTyp(_) => true
             | InfoExp(_)
             | InfoPat(_)
             | InfoDrv(_)
             | InfoTPat(_)
             | InfoMod(_)
             | InfoSig(_)
             | InfoHyp(_)
             | InfoMPat(_)
             | InfoLabel(_)
             | Secondary(_) => false
             }
           );
      let ty = T.int();
      let any = Grammar.Typ(ty);
      List.iter(
        ~f=
          (mark: Mark.t) =>
            check(
              string,
              Mark.show(mark),
              "(static error)",
              Haz3lcore.ErrorPrint.string_of_marks(info, [mark]),
            ),
        Mark.[
          DynamicError(DivideByZero),
          BuiltinError(ArgumentMustBeTuple),
          Free("x"),
          IsBadPartialAp(NoDeferredArgs),
          InexhaustiveMatch([], any),
          InvalidUseMode({
            bad_typ: ty,
            inner_typ: ty,
          }),
          BadTrivAp(ty),
          DotOperatorRequiresTuple,
          TupleExtensionRequiresTuples,
          LabelNotFound("a", []),
          BadOperator("+"),
          BadLivelitModel(ty),
          IsLivelitName({
            name: "x",
            exp_t: ty,
          }),
          InvalidLabel("a", []),
          DuplicateLabel("a", ty),
          UnexpectedLabelSort("a"),
          TPatShadowsType("Int", BaseTyp),
          TPatNotAVar(NotCapitalized),
          IsDeferral(InAp),
          FreeConstructor("A"),
          CtrPatMissingArg("A"),
          CtrExtraArg("A"),
          CompareFun({
            ty,
            found: {
              members: [],
              ty,
            },
          }),
          NoMeet(List, []),
          Redundant,
          ExpectedConstructor,
          ExpectedSignatureName,
          ExpectedTheoremName,
          IsMulti,
          DuplicateVar("x", ty),
          ModuleMissingMembers(["x"]),
          ModuleMemberNotFound({
            name: "x",
            members: [],
          }),
          ModuleMemberIsType("x"),
          SigDuplicateMember(Val("x", ty)),
        ],
      );
    },
  );

/* Writing `ann` where `ana` is expected marks exactly `expected`, each shown
   as its sort and message. */
let misfit_marks = ((ana, ann, expected)) =>
  marks_by_sort(
    "An ascription that does not fit is marked on a type: "
    ++ ann
    ++ " as "
    ++ ana,
    "type T = Int in let x : " ++ ana ++ " = (? : " ++ ann ++ ") in 1",
    expected,
  );

/* The parentheses directly around a tuple are drawn with its mark. */
let parens_enclose = (name, program, ~tuple) =>
  test_case(
    name,
    `Quick,
    () => {
      let map = statics(parse_exp(program));
      let (parens, inner) =
        Id.Map.data(map)
        |> List.find_map(~f=tuple)
        |> Option.value_exn(~message="no parenthesized tuple");
      check(
        option(string),
        "enclosing parentheses",
        Some(Id.to_string(parens)),
        Haz3lcore.ErrorSites.enclosing_parens(~info_map=map, inner)
        |> Option.map(~f=Id.to_string),
      );
    },
  );

let programs = [
  "let f : Int -> Bool = fun x -> x + 1 in f(1)",
  {|let r : Int = if true then 1 else "s" in r|},
  "(a=1, b=1) : Int",
  "((a=1, b=1)) : Int",
  "[1, 2] : Int",
  {|[1, "s"] : [Int]|},
  {|[1, "s", 3]|},
  "let p : (a=Int, b=Int) = (a=1, b=2, c=3) in p",
  "let x : (Int, Int) = (a=1, 2) in x",
  "type T = A + B in let x : Int = A in x",
  "module M : { let f : Int -> Bool } = { let f(x) = x + 1 } in M.f(1)",
  {|let p : (a=Int, b=Int) = (a=1, b="s", c=3) in p|},
  "let p : (a=Int, b=Int) = (a=1, c=3) in p",
  "let x : String = 4 in x",
  {|if false then 1 else ("" : ?)|},
  {|if true then 1 else "a"|},
  {|case 1 | 0 => true | _ => "a" end|},
  "module M = { let x = 1 } in M + 1",
  /* From hazel-programs/docs/reference/modules.hz: a module whose members
     do not fit its signature. */
  "module M : {let x : Int} = {let x = true} in M.x",
  "module M : {let x : Int; let y : Bool} = {let x = 1; let y = 2} in M.y",
  "let tm : (x=Int) = {let x = true} in tm",
  "let x : Option(Int) = None in x",
  "let x : Option(Int) = Some(1) in x",
  "let x : Either(Int, Bool) = L(1) in x",
  "let f = fun x -> Some(x) in f(1)",
  "type MyInt = Int in (None : Option(MyInt))",
  "type Flip(a, b) = Either(b, a) in let x : Flip(Int, Bool) = L(true) in x",
  "type Id(a) = a in let x : Id(Option(Int)) = Some(1) in x",
  "type Foo(a) = + A(a) in let x : Foo(Bool) = None in x",
  "let f = fun o -> case o | Some(n) => n | None => 0 end in f(Some(5))",
  /* The function is cast to the order the arguments are written in. */
  "let f = fun (a=x : Int, b=y : Int) -> x - y in f(b=_, a=_)(10, 3)",
  /* Arms typed at their pattern's module path. */
  "let x = { type T = Bool; let v : T = true } in case x | m => (m.v : m.T) | _ => 1 end",
  "case { type T = Int } | m => (fun (x : m.T) -> x) end",
  "let x = { type T = Bool; let v : T = true } in case x | m => m.v | _ => 1 end",
];

/* Fixes whose binder fits what is expected, leaves it open, or conflicts
   with it, in whole or in part. */
let fixes = [
  "let x : Int = fix (f : Int) -> 1 in x",
  "let x : Int = fix f -> 1 in x",
  "let x : Int = fix (f : Bool) -> true in x",
  {|let f : (Int, Bool) = fix (x : String, y) -> (x, true) in f|},
  {|let f : (a=Int, b=Bool) = fix (x : (b=?, a=String)) -> (b=true, a="s") in f|},
  "let p : (Int, Int) = fix (a=x, y) -> (1, 2) in p",
  "let p : (Int, Int) = fix (1=x, y) -> (1, 2) in p",
  "let p : (Int, Int) = fix (?=x, y) -> (1, 2) in p",
  "let p : (a=Int, b=Int) = fix (a=x, a=y) -> (a=1, b=2) in p",
  {|let p : (Int, Bool) = fix (a=x : String, y) -> ("s", true) in p|},
  "let p : (?, Int) = fix ((a=x, a=y), z) -> ((1, 2), 3) in p",
];

let probe_site = program => {
  let map = statics(parse_exp(program));
  let f =
    info_where(
      map,
      fun
      | Var("f") => true
      | _ => false,
    );
  (map, f);
};

let tests = (
  "Statics.Settling",
  [
    self_typed(
      "A call keeps the dot in its argument when a manifest member unfolds",
      "type H={type T;type V=T} in fun (a:{let i:H}, f:H->H) -> let _=([]:[f(a.i).V]) in 0",
    ),
    test_case(
      "auto-probing reads types in their type context",
      `Quick,
      () => {
        let (map, f) = probe_site("type R = Int -> Int in fun f -> (f : R)");
        let id = Exp.rep_id(f.user_term);
        /* The expression sees a local R. Its expectation still names the outer R. */
        let ctx =
          Ctx.extend_alias(
            f.ctx,
            Option.value_exn(Typ.var_of(f.ana)),
            Id.mk(),
            Typ.fresh(Atom(Int)),
          );
        let data =
          Info.InfoExp({
            ...f,
            ctx,
          });
        let map = Id.Map.set(map, ~key=id, ~data);
        check(
          bool,
          "outer R is an arrow",
          true,
          Haz3lcore.MultiProbe.has_function_type(id, map),
        );
      },
    ),
    test_case(
      "A ? expected to be a function counts as one for auto-probing",
      `Quick,
      () => {
        let is_function = program => {
          let (map, f) = probe_site(program);
          Haz3lcore.MultiProbe.has_function_type(
            Exp.rep_id(f.user_term),
            map,
          );
        };
        check(
          bool,
          "expected to be a function",
          true,
          is_function("fun f -> (f : Int -> Int)"),
        );
        check(
          bool,
          "expected to be a function by its name",
          true,
          is_function("type R = Int -> Int in fun f -> (f : R)"),
        );
        check(
          bool,
          "an unknown expectation alone is no evidence of a function",
          false,
          is_function("type R = ? in fun f -> (f : R)"),
        );
        check(
          bool,
          "expected to be an Int",
          false,
          is_function("fun f -> (f : Int)"),
        );
      },
    ),
    marked_with(
      "Branches that do not meet leave a variable bound to them unknown, not to be inferred",
      {|let f = if true then 1 else "a" in f([1, "s"])|},
      [
        "Expecting branches to have consistent types but got types: Int, String",
      ],
    ),
    marked_with(
      "Cases that do not meet leave a variable bound to them unknown, not to be inferred",
      {|let f = case 1 | 0 => (fun x -> x + 1) | _ => "a" end in f([1, "s"])|},
      [
        "Expecting branches to have consistent types but got types: ? -> Int, String",
      ],
    ),
    marked_with(
      "A tuple missing its one expected label says label, not labels",
      "(a=1, c=2) : (b=Int, Int)",
      [
        "Missing label b; expecting label b",
        "Unexpected label a; expecting label b",
        "Unexpected label c; expecting label b",
      ],
    ),
    marked_with(
      "So does one with a mistyped label",
      "(a=1, 2) : (b=Int, Int)",
      [
        "Missing label b; expecting label b",
        "Unexpected label a; expecting label b",
      ],
    ),
    marked_once(
      "A function body that fails the return type is marked, not the function",
      "let f : Int -> Bool = fun x -> x + 1 in f(1)",
      "Expecting type Bool but got inconsistent type Int",
    ),
    marked_once(
      "A branch that fails the expected type is marked, not the if",
      {|let r : Int = if true then 1 else "s" in r|},
      "Expecting type Int but got inconsistent type String",
    ),
    marked_once(
      "A tuple that is not of the expected type is marked with its type",
      "(a=1, b=1) : Int",
      "Expecting type Int but got inconsistent type (a=Int, b=Int)",
    ),
    marked_once(
      "Parentheses do not repeat the mark of what they enclose",
      "((a=1, b=1)) : Int",
      "Expecting type Int but got inconsistent type (a=Int, b=Int)",
    ),
    marked_once(
      "A list that is not of the expected type is marked with its type",
      "[1, 2] : Int",
      "Expecting type Int but got inconsistent type [Int]",
    ),
    marked_once(
      "A list in synthesis whose elements do not meet is marked",
      {|[1, "s", 3]|},
      "Expecting elements to have consistent types but got types: Int, String, Int",
    ),
    marked_once(
      "Lists appended in synthesis whose elements do not meet are marked",
      {|[1] @ ["s"]|},
      "Expecting operands to have consistent types but got types: [Int], [String]",
    ),
    marked_once(
      "Against a list type, only the element that does not fit is marked",
      {|let xs : [Int] = [1, "s"] in xs|},
      "Expecting type Int but got inconsistent type String",
    ),
    unmarked(
      "Against an unknown type, elements need not meet",
      {|let f : ? -> ? = fun x -> x in f([1, "s"])|},
    ),
    marked_with(
      "A tuple with an unexpected entry is marked for its size, the entry for its label",
      "let p : (a=Int, b=Int) = (a=1, b=2, c=3) in p",
      [
        "Expecting a tuple of 2 elements but got 3 elements",
        "Unexpected label c; expecting labels a, b",
      ],
    ),
    marked_with(
      "A label where none is expected does not hide that the tuple is too long",
      "let x : (Int, Int) = (a=1, 2, 3) in x",
      [
        "Expecting a tuple of 2 elements but got 3 elements",
        "Unexpected label a; no labels were expected",
      ],
    ),
    marked_with(
      "The other entries are still checked against their labels' types",
      {|let p : (a=Int, b=Int) = (a=1, b="s", c=3) in p|},
      [
        "Expecting a tuple of 2 elements but got 3 elements",
        "Expecting type Int but got inconsistent type String",
        "Unexpected label c; expecting labels a, b",
      ],
    ),
    marked_with(
      "A tuple also missing a label is marked for its shape",
      "let p : (a=Int, b=Int) = (a=1, c=3) in p",
      [
        "Missing label b; expecting labels a, b",
        "Unexpected label c; expecting labels a, b",
      ],
    ),
    test_case(
      "A mismatch is kept beside a node's other marks",
      `Quick,
      () => {
        let map = statics(parse_exp("[fun 1 -> 2] : [Int]"));
        switch (marked(map)) {
        | [InfoExp({ user_term: { term: Fun(_), _ }, marks, _ })] =>
          check(
            list(string),
            "marks",
            ["InexhaustiveMatch", "ExpectationMismatch"],
            List.map(marks, ~f=m =>
              switch (m) {
              | InexhaustiveMatch(_) => "InexhaustiveMatch"
              | ExpectationMismatch(_) => "ExpectationMismatch"
              | _ => "other"
              }
            ),
          )
        | infos =>
          fail(
            Printf.sprintf(
              "expected only the function marked, got %d",
              List.length(infos),
            ),
          )
        };
      },
    ),
    marked_once(
      "A free constructor is marked only for being free",
      "let xs : [Int] = A in xs",
      "Constructor is not defined",
    ),
    test_case(
      "The type projector reads what is written, not the settled type",
      `Quick,
      () => {
        let map = statics(parse_exp("let x : String = 4 in x"));
        let four =
          info_where(
            map,
            fun
            | Atom(Int(_)) => true
            | _ => false,
          );
        check(
          option(testable_typ),
          "self type",
          Some(T.int()),
          Haz3lcore.TypeProj.self_ty(InfoExp(four)),
        );
      },
    ),
    types_of(
      "A constructor's syn type is its own type, not the one it settled on",
      "type T = A + B in let x : Int = A in x",
      fun
      | Constructor(_) => true
      | _ => false,
      ~syn=T.var("T"),
      ~elab_syn=T.int(),
    ),
    marked_once(
      "Parentheses around a pattern do not repeat its mark",
      "let f : Int -> Int = fun (x : String) -> 1 in f(1)",
      "Expecting type Int but got inconsistent type String",
    ),
    marked_once(
      "Nested parentheses around a pattern do not repeat its mark",
      "let f : Int -> Int = fun ((x : String)) -> 1 in f(1)",
      "Expecting type Int but got inconsistent type String",
    ),
    marked_once(
      "A tuple pattern does not repeat the mark of an entry",
      "let f : (Int, Int) -> Int = fun (a, (b : String)) -> 1 in f((1, 2))",
      "Expecting type Int but got inconsistent type String",
    ),
    marked_once(
      "A list pattern does not repeat the mark of an element",
      {|case [1] | [1, "s"] => 0 | _ => 1 end|},
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "An ascription that does not fit is marked on its type",
      {|let x : Int = ("s" : String) in x|},
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "An ascription is marked on the part of its type that does not fit",
      {|let p : (a=Int, b=[Int]) = ((a=1, b=["s"]) : (a=Int, b=[String])) in p|},
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A pattern's ascription is marked on its type",
      "case 1 | (x : String) => 0 end",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    test_case(
      "A tuple type that does not fit is marked on the tuple, drawn with its parentheses",
      `Quick,
      () => {
        let map = statics(parse_exp("let x : Int = (? : (Int, Int)) in x"));
        switch (marked(map)) {
        | [InfoTyp({ user_term: tuple, _ } as info)]
            when
              switch (Typ.written_term(tuple)) {
              | Prod(_) => true
              | _ => false
              } =>
          check(
            string,
            "message",
            "Expecting type Int but got inconsistent type (Int, Int)",
            Haz3lcore.ErrorPrint.string_of_marks(InfoTyp(info), info.marks),
          );
          check(
            bool,
            "drawn with its parentheses",
            true,
            Haz3lcore.ErrorSites.enclosing_parens(
              ~info_map=map,
              Typ.rep_id(tuple),
            )
            |> Option.bind(~f=parens => Statics.Map.lookup(parens, map))
            |> Option.exists(~f=info =>
                 String.equal(Info.cls_label(info), Cls.show(Typ(Parens)))
               ),
          );
        /* The one mark must be on a written tuple type. No other list of
           marked nodes will do, whatever sorts and types are added. */
        | _ => fail("expected one marked tuple type")
        };
      },
    ),
    one_mark_on_typ(
      "A tuple type of the wrong size is marked for its shape",
      "let x : (Int, Int) = (? : (Int, Int, Int)) in x",
      ~on="Int, Int, Int",
      "Expecting a tuple of 2 elements but got 3 elements",
    ),
    marks_by_sort(
      "A tuple type with the wrong labels is marked for its shape, and the labels for being wrong",
      "let x : (a=Int, b=Int) = (? : (a=Int, c=Int)) in x",
      [
        "Label: Unexpected label c; expecting labels a, b",
        "Typ: Missing label b; expecting labels a, b",
      ],
    ),
    one_mark_on_typ(
      "An arrow type wrong in both its parts is marked once, as a whole",
      "let x : Int -> Int = (? : String -> Bool) in x",
      ~on="String -> Bool",
      "Expecting type Int -> Int but got inconsistent type String -> Bool",
    ),
    one_mark_on_typ(
      "An alias that is expected is unfolded to find the part that does not fit",
      "type F = Int -> Int in let f : F = (? : String -> Int) in f",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A projected tuple type that is expected is stepped into to find the part that does not fit",
      "type P = (a=(Int, Int), b=Int) in let x : P..a = (? : (Int, String)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    marks_by_sort(
      "A tuple is matched with a projected type whose field is an alias",
      {|type I = (Int, Bool) in type P = (a=I, b=Int) in let x : P..a = (1, "no") in x|},
      ["Exp: Expecting type Bool but got inconsistent type String"],
    ),
    one_mark_on_typ(
      "A pattern's ascription with a tuple type is marked on the entry that does not fit",
      "case (1, 2) | ((a, b) : (Int, String)) => a end",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "Parentheses within the type are not part of the message",
      "let x : (Int, Int) = (? : ((String), Int)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A signature that fits within a tuple type leaves the entry that does not fit to be marked",
      "let x : (Int, { let a : Int }) = (? : (String, { let a : Int })) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A signature that fits as an arrow's result leaves the argument to be marked",
      "let x : Int -> { let a : Int } = (? : String -> { let a : Int }) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      /* A signature is the type of a module, not a tuple: it meets only a
         signature, so there are no tuple shapes to compare. */
      "A signature where a tuple type is expected gets the general message",
      "let x : (a=Int, b=Int) = (? : { let a : Int; let b : Int; let c : Int }) in x",
      ~on="{ let a:Int; let b:Int; let c:Int }",
      "Expecting type (a=Int, b=Int) but got inconsistent type { let a:Int; let b:Int; let c:Int }",
    ),
    one_mark_on_typ(
      "An expected _= entry is read as its type",
      "let x : (_=Int, Int) = (? : (String, Int)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "An ascribed _= entry is read as its type",
      "let x : (Int, Int) = (? : (_=String, Int)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A _= entry on both sides is read as its type",
      "let x : (_=Int, Int) = (? : (_=String, Int)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "An ascribed _= entry is stepped into to find the part that does not fit",
      "let x : (Int -> Int, Int) = (? : (_=String -> Int, Int)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A folded type that does not fit is marked whole, without the fold in the message",
      "let x : Int = (? : ^^fold(String)) in x",
      ~on="(String)",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A list type that does not fit is marked on its element type",
      "let xs : [Int] = (? : [String]) in xs",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A sum type with one differing constructor argument is marked on that argument",
      "let x : A + B(Int) = (? : (A + B(String))) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A sum type with constructors in another order is still stepped into",
      "let x : A + B(Int) = (? : (B(String) + A)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A sum type wrong in two constructor arguments is marked once, as a whole",
      "let x : A(Int) + B(Int) = (? : (A(String) + B(Bool))) in x",
      ~on="A(String) + B(Bool)",
      "Expecting type + A(Int) + B(Int) but got inconsistent type + A(String) + B(Bool)",
    ),
    one_mark_on_typ(
      "A sum type with different constructors is marked whole",
      "let x : A + B = (? : (A + C)) in x",
      ~on="A + C",
      "Expecting type + A + B but got inconsistent type + A + C",
    ),
    one_mark_on_typ(
      "A sum type where a constructor has an argument on only one side is marked whole",
      "let x : A + B(Int) = (? : (A(Int) + B(Int))) in x",
      ~on="A(Int) + B(Int)",
      "Expecting type + A + B(Int) but got inconsistent type + A(Int) + B(Int)",
    ),
    one_mark_on_typ(
      "A recursive type is marked on the part of its body that does not fit",
      "let x : rec t -> (Int, t) = (? : rec t -> (String, t)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A recursive sum type marks the recursive variable where an argument does not fit",
      "let x : rec t -> A + B(Int) = (? : (rec t -> A + B(t))) in x",
      ~on="t",
      "Expecting type Int but got inconsistent type t",
    ),
    one_mark_on_typ(
      "A recursive type with a different binder name is alpha-renamed to find the misfit part",
      "let x : rec u -> A + B(u) = (? : (rec t -> A + B(Int))) in x",
      ~on="Int",
      "Expecting type t but got inconsistent type Int",
    ),
    one_mark_on_typ(
      "A recursive type alias that is expected is unfolded and alpha-renamed to find the misfit part",
      "type L = A + B(L) in let x : L = (? : (rec t -> A + B(Int))) in x",
      ~on="Int",
      "Expecting type t but got inconsistent type Int",
    ),
    one_mark_on_typ(
      "A polymorphic type is marked on the part of its body that does not fit",
      "let f : poly a -> a -> Int = (? : poly a -> a -> String) in f",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A polymorphic type with a different binder name is alpha-renamed to find the misfit part",
      "let f : poly a -> a -> a = (? : poly b -> b -> Int) in f",
      ~on="Int",
      "Expecting type b but got inconsistent type Int",
    ),
    one_mark_on_typ(
      "A type that binds several variables is stepped into, its names in another order",
      "let f : poly a, b -> (a, b, Int) = (? : poly b, a -> (b, Bool, Int)) in f",
      ~on="Bool",
      "Expecting type a but got inconsistent type Bool",
    ),
    one_mark_on_typ(
      "A type that binds another number of variables is marked whole",
      "let f : poly a, b -> Int = (? : poly a -> Int) in f",
      ~on="poly a -> Int",
      "Expecting type poly a, b -> Int but got inconsistent type poly a -> Int",
    ),
    one_mark_on_typ(
      "A type application is marked on the argument that does not fit",
      "type P(a, b) = (a, b) in let x : P(Int, Int) = (? : P(Int, String)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A type application is stepped into where an alias of one is expected",
      "type Q = Either(Int, [Int]) in let x : Q = (? : Either(Int, [String])) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A recursive type function's application is marked on the argument that does not fit",
      "type L(a) = + N + C(a, L(a)) in let x : L(Int) = (? : L(String)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A type application two of whose arguments do not fit is marked once, as a whole",
      "let x : Either(Int, Int) = (? : Either(Bool, String)) in x",
      ~on="Either(Bool, String)",
      "Expecting type Either(Int, Int) but got inconsistent type Either(Bool, String)",
    ),
    one_mark_on_typ(
      "An application of another type function is marked whole",
      "let x : Option(Int) = (? : Either(Int, Int)) in x",
      ~on="Either(Int, Int)",
      "Expecting type Option(Int) but got inconsistent type Either(Int, Int)",
    ),
    one_mark_on_typ(
      "A pattern's ascription is marked on the type argument that does not fit",
      "case (? : Option(Int)) | (x : Option(String)) => 0 end",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    marks_by_sort(
      "An ill-kinded part is marked for its kind, and does not hide the part that does not fit",
      "let x : (Int, Int) = (? : (Option, String)) in x",
      [
        "Typ: Expected a type, but found a type function of kind Type -> Type; apply it to type arguments, e.g. T(Int)",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    one_mark_on_typ(
      "A nested polymorphic type with swapped binder names avoids capture",
      "let f : poly b -> poly a -> (b, a) = (? : poly a -> poly b -> (a, Int)) in f",
      ~on="Int",
      "Expecting type b but got inconsistent type Int",
    ),
    marks_by_sort(
      "A polymorphic type whose binder is named after a base type is marked whole",
      "let f : poly a -> a = (? : poly Int -> Int) in f",
      [
        "TPat: Can't shadow type Int",
        "Typ: Expecting type poly a -> a but got inconsistent type poly Int -> Int",
      ],
    ),
    marks_by_sort(
      "An expected polymorphic type whose binder names a base type steps into its body under the written binder",
      "let f : poly Int -> Int = (? : poly a -> a) in f",
      [
        "TPat: Can't shadow type Int",
        "Typ: Expecting type Int but got inconsistent type a",
      ],
    ),
    marks_by_sort(
      "A base-type binder renamed under another of that name is still marked whole",
      "let x : poly Int -> Bool = (? : poly Int -> poly Int -> Int) in x",
      [
        "TPat: Can't shadow type Int",
        "TPat: Can't shadow type Int",
        "TPat: Can't shadow type Int",
        "Typ: Expecting type poly Int -> Bool but got inconsistent type poly Int -> poly Int -> Int",
      ],
    ),
    one_mark_on_typ(
      "A polymorphic type with a ? binder is stepped into when the expected binder is unused",
      "let f : poly a -> Int = (? : poly ? -> String) in f",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A polymorphic type is stepped into when the expected type has a ? binder",
      "let f : poly ? -> Int = (? : poly a -> String) in f",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A polymorphic type with a ? binder is marked whole when the expected binder is used",
      "let f : poly a -> (a, Int) = (? : poly ? -> (Bool, String)) in f",
      ~on="poly ? -> (Bool, String)",
      "Expecting type poly a -> (a, Int) but got inconsistent type poly ? -> (Bool, String)",
    ),
    one_mark_on_typ(
      "A polymorphic type with a ? binder is marked whole even for a single misfit entry when the expected binder is used",
      "let f : poly a -> (a, Int) = (? : poly ? -> (Bool, Int)) in f",
      ~on="poly ? -> (Bool, Int)",
      "Expecting type poly a -> (a, Int) but got inconsistent type poly ? -> (Bool, Int)",
    ),
    one_mark_on_typ(
      "A recursive type with a ? binder is stepped into when the expected binder is unused",
      "let x : (rec t -> A + B(Int)) = (? : (rec ? -> A + B(String))) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "A recursive type whose binder shadows an alias in scope is stepped into",
      "type t = Int in let x : rec u -> (Int, u) = (? : rec t -> (String, t)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    test_case(
      "A recursive type whose binder shadows an alias referenced in the expected type marks the inner part",
      `Quick,
      () => {
        let map =
          statics(
            parse_exp(
              "type t = Int in let x : rec u -> (t, u) = (? : rec t -> (String, t)) in x",
            ),
          );
        switch (marked(map)) {
        | [
            InfoTyp({
              user_term,
              marks:
                [
                  ExpectationMismatch({
                    ana,
                    syn,
                    written_size: None,
                    is_undecided: false,
                  }),
                ],
              _,
            }),
          ] =>
          switch (
            Typ.written_term(user_term),
            Typ.written_term(ana),
            Typ.written_term(syn),
          ) {
          | (Atom(String), Var(ana_var), Atom(String)) =>
            check(string, "expected alias", "t", TyVar.written(ana_var))
          | _ => fail("expected String marked against t")
          }
        /* The mark must name t, not the Int it stands for, and be the only
           one. No other list of marked nodes will do, whatever sorts, types
           and marks are added. */
        | _ => fail("expected only String marked against t")
        };
      },
    ),
    one_mark_on_typ(
      "A recursive type whose binder shadows an alias in scope on both sides is stepped into",
      "type t = Int in let x : rec t -> (Int, t) = (? : rec t -> (String, t)) in x",
      ~on="String",
      "Expecting type Int but got inconsistent type String",
    ),
    one_mark_on_typ(
      "When an outer ? binder cannot absorb the expected binder, a nested polymorphic type is marked whole",
      "let f : poly a -> poly b -> (a, Int) = (? : poly ? -> poly a -> (?, a)) in f",
      ~on="poly ? -> poly a -> (?, a)",
      "Expecting type poly a -> poly b -> (a, Int) but got inconsistent type poly ? -> poly a -> (?, a)",
    ),
    one_mark_on_typ(
      "Compound misfit under an outer ? binder with used expected binder stays in written scope",
      "let f : poly a -> poly b -> (a, Int) = (? : poly ? -> poly a -> (?, [a])) in f",
      ~on="poly ? -> poly a -> (?, [a])",
      "Expecting type poly a -> poly b -> (a, Int) but got inconsistent type poly ? -> poly a -> (?, [a])",
    ),
    one_mark_on_typ(
      "Compound misfit under an outer ? binder with unused expected binder keeps inner written binder name",
      "let f : poly a -> poly a -> (Int, String) = (? : poly ? -> poly a -> (Int, [a])) in f",
      ~on="[a]",
      "Expecting type String but got inconsistent type [a]",
    ),
    one_mark_on_typ(
      "Compound misfit under a recursive ? binder with used expected binder stays in written scope",
      "let x : rec a -> rec b -> (a, Int) = (? : rec ? -> rec a -> (?, [a])) in x",
      ~on="rec ? -> rec a -> (?, [a])",
      "Expecting type rec a -> rec b -> (a, Int) but got inconsistent type rec ? -> rec a -> (?, [a])",
    ),
    one_mark_on_typ(
      "Nested polymorphic misfit inside a tuple marks the inner poly rather than the root tuple",
      "let f : (Int, poly a -> poly b -> (a, Int)) = (? : (Int, poly ? -> poly a -> (?, a))) in f",
      ~on="poly ? -> poly a -> (?, a)",
      "Expecting type poly a -> poly b -> (a, Int) but got inconsistent type poly ? -> poly a -> (?, a)",
    ),
    one_mark_on_typ(
      "An inner written binder does not capture an outer expected binder under a ? binder",
      "let f : poly a -> poly b -> (Int, a) = (? : poly ? -> poly a -> (Int, String)) in f",
      ~on="poly ? -> poly a -> (Int, String)",
      "Expecting type poly a -> poly b -> (Int, a) but got inconsistent type poly ? -> poly a -> (Int, String)",
    ),
    one_mark_on_typ(
      "Compound misfit with an inner written binder matching an outer expected binder is marked whole",
      "let f : poly a -> poly b -> (Int, (a, Bool)) = (? : poly ? -> poly a -> (Int, (a, String))) in f",
      ~on="poly ? -> poly a -> (Int, (a, String))",
      "Expecting type poly a -> poly b -> (Int, (a, Bool)) but got inconsistent type poly ? -> poly a -> (Int, (a, String))",
    ),
    marks_by_sort(
      "An expected inner base-type binder under a ? binder does not rename the written binder to a base type",
      "let f : poly a -> poly Int -> (a, Int) = (? : poly ? -> poly a -> (?, [a])) in f",
      [
        "TPat: Can't shadow type Int",
        "Typ: Expecting type poly a -> poly Int -> (a, Int) but got inconsistent type poly ? -> poly a -> (?, [a])",
      ],
    ),
    marks_by_sort(
      "An expected inner base-type binder with a compound misfit under a ? binder is marked whole",
      "let f : poly a -> poly Int -> (a, (Int, Bool)) = (? : poly ? -> poly a -> (?, (a, String))) in f",
      [
        "TPat: Can't shadow type Int",
        "Typ: Expecting type poly a -> poly Int -> (a, (Int, Bool)) but got inconsistent type poly ? -> poly a -> (?, (a, String))",
      ],
    ),
    marks_by_sort(
      "A sum with a repeated constructor is marked whole",
      "let x : (A + B(Int)) = (? : (A + A + B(String))) in x",
      [
        "Typ: Constructor A already used in this sum",
        "Typ: Expecting type + A + B(Int) but got inconsistent type + A + A + B(String)",
      ],
    ),
    marks_by_sort(
      "A sum with an entry that is not a constructor is marked whole",
      "let x : (A + B(Int)) = (? : (A + B(String) + [Int])) in x",
      [
        "Typ: Expected a constructor, found type [Int]",
        "Typ: Expecting type + A + B(Int) but got inconsistent type + A + B(String) + [Int]",
      ],
    ),
    marks_by_sort(
      "A recursive type whose binder is named after a base type is marked whole",
      "let x : rec u -> [u] = (? : rec Int -> Int) in x",
      [
        "TPat: Can't shadow type Int",
        "Typ: Expecting type rec u -> [u] but got inconsistent type rec Int -> Int",
      ],
    ),
    one_mark_on_typ(
      "A written-side type alias that does not fit is marked whole",
      "type F = String -> Int in let f : Int -> Int = (? : F) in f",
      ~on="F",
      "Expecting type Int -> Int but got inconsistent type F",
    ),
    one_mark_on_typ(
      "A written-side type variable that does not fit is marked whole",
      "let f : poly a -> a -> Int = typfun a -> fun x -> (x : a) in f",
      ~on="a",
      "Expecting type Int but got inconsistent type a",
    ),
    one_mark_on_typ(
      "A type projection that does not fit is marked whole",
      "let x : Int = (? : (a=String, b=Int)..a) in x",
      ~on="(a=String, b=Int)..a",
      "Expecting type Int but got inconsistent type (a=String, b=Int)..a",
    ),
    marked_with(
      "A tuple pattern with an unexpected entry is marked for its size, the entry for its label",
      "let f : (a=Int, b=Int) -> Int = fun (a=x, b=y, c=z) -> x in f",
      [
        "Expecting a tuple of 2 elements but got 3 elements",
        "Unexpected label c; expecting labels a, b",
      ],
    ),
    marked_once(
      "A label in a tuple pattern where none is expected is marked on its entry only",
      "let (a=x, y) : (Int, Int) = (1, 2) in x",
      "Unexpected label a; no labels were expected",
    ),
    marked_with(
      "A tuple pattern's other entries are still checked against their labels' types",
      {|let f : (a=Int, b=Int) -> Int = fun (a=x, b="s", c=z) -> x in f|},
      [
        "Expecting a tuple of 2 elements but got 3 elements",
        "Expecting type Int but got inconsistent type String",
        "Unexpected label c; expecting labels a, b",
      ],
    ),
    marked_with(
      "A tuple pattern also missing a label is marked for its shape",
      "let f : (a=Int, b=Int) -> Int = fun (a=x, c=z) -> x in f",
      [
        "Missing label b; expecting labels a, b",
        "Unexpected label c; expecting labels a, b",
      ],
    ),
    marked_once(
      "A known constructor that does not fit names its type alias",
      "type T = A + B in let x : Int = A in x",
      "Expecting type Int but got inconsistent type T",
    ),
    marked_once(
      "A known constructor function that does not fit names its result's alias",
      "type Tree = Leaf(Int) + Node(Tree, Tree) in let x : Int = Leaf in x",
      "Expecting type Int but got inconsistent type Int -> Tree",
    ),
    unmarked(
      "A type alias shadowed inside a body leaves the outer alias's terms fitting",
      "type T = Int in let a : T = 1 in let x : T = (type T = String in a) in x",
    ),
    types_of(
      "A shadowing type alias's syn type keeps the outer alias it does not bind",
      "type T = Int in let a : T = 1 in let x : T = (type T = String in a) in x",
      fun
      | TyAlias(_, t, _) =>
        switch (Typ.written_term(t)) {
        | Atom(String) => true
        | _ => false
        }
      | _ => false,
      ~syn=T.var("T"),
      ~elab_syn=T.var("T"),
    ),
    marked_once(
      "A label where none is expected is marked once, on its entry",
      "let x : (Int, Int) = (a=1, 2) in x",
      "Unexpected label a; no labels were expected",
    ),
    marked_with(
      "A tuple that does not fit keeps an unexpected label in its type",
      "(?, a=?) : ()",
      [
        "Expecting type () but got inconsistent type (?, a=?)",
        "Unexpected label a; no labels were expected",
      ],
    ),
    marked_with(
      "The value of a misplaced label is checked against its place's type",
      {|let x : (Int, Int) = (a="s", 2) in x|},
      [
        "Expecting type Int but got inconsistent type String",
        "Unexpected label a; no labels were expected",
      ],
    ),
    marked_once(
      "A module member's function body that fails its signature is marked, not the module",
      "module M : { let f : Int -> Bool } = { let f = fun x -> x + 1 } in M.f(1)",
      "Expecting type Bool but got inconsistent type Int",
    ),
    marked_once(
      "A module member's shorthand is checked against its signature",
      "module M : { let f : Int -> Bool } = { let f(x) = x + 1 } in M.f(1)",
      "Expecting type Bool but got inconsistent type Int",
    ),
    unmarked(
      "A module member's shorthand that fits its signature is unmarked",
      "module M : { let f : Int -> Int } = { let f(x) = x + 1 } in M.f(1)",
    ),
    marked_once(
      "A label where none is expected in a tuple pattern is marked once",
      "let f : (Int, Int) -> Int = fun (a=x, y) -> x in f",
      "Unexpected label a; no labels were expected",
    ),
    marked_once(
      "A constructor application pattern that does not fit is marked, not its constructor, and is not matched against",
      "type T = A(Int) + B in case true | A(x) => 1 end",
      "Expecting type Bool but got inconsistent type T",
    ),
    marked_once(
      "Parentheses around a constructor application pattern do not repeat its mark",
      "type T = A(Int) + B in case 1 | (A(x)) => x | _ => 0 end",
      "Expecting type Int but got inconsistent type T",
    ),
    marked_with(
      "A constructor application pattern that fits is unmarked",
      "type T = A(Int) + B in case A(1) | A(x) => x | B => 0 end",
      [],
    ),
    marked_once(
      "A nullary constructor of the expected sum, applied, is marked once",
      "let x : + U = U(3) in 1",
      "Constructor U takes no argument",
    ),
    marked_once(
      "A nullary constructor of the expected family, applied, is marked once",
      "type T(a) = N + S(a) in let x : T(Int) = N(3) in 1",
      "Constructor N takes no argument",
    ),
    marked_once(
      "A nullary constructor of the matched sum, applied, is marked once",
      "module M = { type T = + A } in fun (x : M.T) -> case x | A(n) => 1 end",
      "Constructor A takes no argument",
    ),
    marked_once(
      "A deferred constructor keeps its expected payload",
      "(Some(_) : Bool -> Option(Int))",
      "Expecting type Bool -> Option(Int) but got inconsistent type Int -> Option(Int)",
    ),
    marked_once(
      "A supplied field of a deferred constructor is checked at its instance",
      "type T(a) = + B((a,a)) in let f : Int -> T(Int) = B(true,_) in f(0)",
      "Expecting type Int but got inconsistent type Bool",
    ),
    marked_once(
      "An explicitly instantiated nullary constructor cannot be deferred",
      "None@<Int>(_)",
      "Constructor None takes no argument",
    ),
    marked_once(
      "A nullary constructor given its types and applied is marked once",
      "(None@<Int>)(3)",
      "Constructor None takes no argument",
    ),
    marked_once(
      "A nullary constructor given too many types and applied is not marked for the argument",
      "None@<Int, Int>(3)",
      "The polymorphic value takes 1 type argument, got 2",
    ),
    marked_once(
      "A module of a constructor's looks, given a type and applied, is no function",
      "module M = typfun a -> 1 in M@<Int>(3)",
      "Expecting type ? -> ? but got inconsistent type Int",
    ),
    marked_once(
      "A nullary constructor in parentheses, partially applied, is marked once",
      "let x : + U = (U)(_) in 1",
      "Constructor U takes no argument",
    ),
    marked_once(
      "An unapplied constructor where a function of two arguments is expected does not fit",
      "let f : Int -> Int -> (+ S(Int)) = S in 1",
      "Expecting type Int -> Int -> (+ S(Int)) but got inconsistent type Int -> (+ S(Int))",
    ),
    marked_once(
      "Parentheses around an applied term that is no function do not repeat its mark",
      "(1)(2)",
      "Expecting type ? -> ? but got inconsistent type Int",
    ),
    marked_once(
      "A nullary constructor where a function is expected does not fit",
      "let f : Int -> (+ U) = U in 1",
      "Expecting type Int -> (+ U) but got inconsistent type (+ U)",
    ),
    marks_by_sort(
      "An applied nullary constructor pattern is marked on its head and matches as a hole",
      "type T = A(Int) + B in case B | B(x) => 1 | A(y) => y end",
      ["Pat: Constructor B takes no argument"],
    ),
    marks_by_sort(
      "A constructor in the scrutinee's module is known even with an extra argument",
      "module M = { type T = + B } in case (? : M.T) | B(_) => 1 end",
      ["Pat: Constructor B takes no argument"],
    ),
    marks_by_sort(
      "An outer constructor with a payload cannot take a nullary pattern's place",
      "type U = + B(Int) in module M = { type T = + B } in case (? : M.T) | (B)(_) => 1 end",
      ["Pat: Constructor B takes no argument"],
    ),
    marks_by_sort(
      "An outer constructor with a payload cannot take a nullary expression's place",
      "type U = + B(Int) in module M = { type T = + B } in let x : M.T = B(1) in x",
      ["Exp: Constructor B takes no argument"],
    ),
    marks_by_sort(
      "A folded constructor of an anonymous sum is known even with an extra argument",
      "case (? : (+ B)) | ^^fold(B)(_) => 1 end",
      ["Pat: Constructor B takes no argument"],
    ),
    marks_by_sort(
      "A nullary constructor in an expected result type is known even at an arrow",
      "module M = { type T = + B } in let f : Int -> M.T = B in f",
      ["Exp: Expecting type Int -> M.T but got inconsistent type M.T"],
    ),
    marks_by_sort(
      "An applied free constructor pattern is marked on its head and matches as a hole",
      "case true | Unk(x) => 1 end",
      ["Pat: Constructor is not defined"],
    ),
    marks_by_sort(
      "Parentheses around a nullary constructor head do not repeat its mark",
      "type T = A(Int) + B in case B | ((B))(x) => 1 | A(y) => y end",
      ["Pat: Constructor B takes no argument"],
    ),
    marks_by_sort(
      "A folded nullary constructor head is marked once and matches as a hole",
      "type T = A(Int) + B in case B | ^^fold(B)(x) => 1 end",
      ["Pat: Constructor B takes no argument"],
    ),
    marks_by_sort(
      "A parenthesized free constructor head still matches as a hole",
      "case true | (Unk)(x) => 1 end",
      ["Pat: Constructor is not defined"],
    ),
    marked_once(
      "A parenthesized valid constructor head still requires the other cases",
      "type T = A(Int) + B in case B | (A)(x) => 1 end",
      "Match is not exhaustive",
    ),
    marked_with(
      "A repeated label in a tuple pattern is marked as a duplicate, not as a mismatch",
      "let (a=x, a=y) : (a=Int, b=Int) = (a=1, b=2) in x",
      ["Duplicate label", "Duplicate label"],
    ),
    marked_with(
      "A repeated label in a tuple is marked as a duplicate, not as a mismatch",
      "let x : (a=Int, b=Int) = (a=1, a=2) in x",
      ["Duplicate label", "Duplicate label"],
    ),
    marked_with(
      "An entry of a tuple pattern with an invalid label is marked for its label, not as a mismatch",
      "let (1=x, y) : (Int, Int) = (1, 2) in y",
      ["\"1\" isn't a valid token"],
    ),
    marked_with(
      "An entry of a tuple with an invalid label is marked for its label, not as a mismatch",
      "let x : (Int, Int) = (1=1, 2) in x",
      ["\"1\" isn't a valid token"],
    ),
    marks_by_sort(
      "An entry of a labeled tuple pattern with an invalid label is marked for its label, not as a mismatch",
      "let (1=x, y) : (a=Int, b=Int) = (a=1, b=2) in y",
      ["Label: \"1\" isn't a valid token"],
    ),
    marks_by_sort(
      "An entry of a labeled tuple with an invalid label is marked for its label, not as a mismatch",
      "let x : (a=Int, b=Int) = (1=1, b=2) in x",
      ["Label: \"1\" isn't a valid token"],
    ),
    marks_by_sort(
      "A tuple with an invalid label is still marked for its size",
      "let x : (Int, Int) = (1=1, 2, 3) in x",
      [
        "Exp: Expecting a tuple of 2 elements but got 3 elements",
        "Label: \"1\" isn't a valid token",
      ],
    ),
    marks_by_sort(
      "A tuple pattern with an invalid label is still marked for its size",
      "let (1=x, y, z) : (Int, Int) = (1, 2) in y",
      [
        "Label: \"1\" isn't a valid token",
        "Pat: Expecting a tuple of 2 elements but got 3 elements",
      ],
    ),
    marks_by_sort(
      "A tuple too long even without its repeated label is still marked for its size",
      "let x : (a=Int, b=Int) = (a=1, a=2, b=3, 4) in x",
      [
        "Exp: Expecting a tuple of 2 elements but got 4 elements; missing label a",
        "Label: Duplicate label",
        "Label: Duplicate label",
      ],
    ),
    marks_by_sort(
      "A tuple's size counts its repeated labels",
      "let x : (Int, Int, Int) = (a=1, a=2) in x",
      [
        "Exp: Expecting a tuple of 3 elements but got 2 elements",
        "Label: Unexpected label a; no labels were expected",
        "Label: Unexpected label a; no labels were expected",
      ],
    ),
    marks_by_sort(
      "A tuple pattern's size counts its repeated labels",
      "let (a=x, a=y) : (Int, Int, Int) = (1, 2, 3) in x",
      [
        "Label: Unexpected label a; no labels were expected",
        "Label: Unexpected label a; no labels were expected",
        "Pat: Expecting a tuple of 3 elements but got 2 elements",
      ],
    ),
    marks_by_sort(
      "A tuple type's size counts its repeated labels",
      "let x : (Int, Int, Int) = (? : (a=Int, a=Int)) in x",
      [
        "Label: Duplicate label",
        "Label: Duplicate label",
        "Typ: Expecting a tuple of 3 elements but got 2 elements",
      ],
    ),
    marks_by_sort(
      "A tuple type of the right size with its repeats is not marked for its size",
      "let x : (Int, Int) = (? : (a=Int, a=Int)) in x",
      ["Label: Duplicate label", "Label: Duplicate label"],
    ),
    marks_by_sort(
      "A tuple type in further parentheses is counted with its repeated labels",
      "let x : (Int, Int) = (? : ((a=Int, a=Int))) in x",
      ["Label: Duplicate label", "Label: Duplicate label"],
    ),
    marks_by_sort(
      "A name for a tuple type is marked for the size of the type it stands for",
      "type t = (a=Int, a=Int) in let x : (Int, Int, Int) = (? : t) in x",
      [
        "Label: Duplicate label",
        "Label: Duplicate label",
        "Typ: Expecting a tuple of 3 elements but got 2 elements",
      ],
    ),
    marks_by_sort(
      "A tuple that is the right size with some of its repeats is marked for its labels only",
      "let x : (a=Int, b=Int) = (a=1, a=2, a=3) in x",
      [
        "Label: Duplicate label",
        "Label: Duplicate label",
        "Label: Duplicate label",
      ],
    ),
    marked_with(
      "A cons pattern with a wrong head is still checked for coverage",
      {|case [1] | "s" :: xs => 1 end|},
      [
        "Expecting type Int but got inconsistent type String",
        "Match is not exhaustive",
      ],
    ),
    marked_with(
      "A repeated label after a missing one in a tuple pattern is a duplicate, not a mismatch",
      "let (a=x, a=y) : (b=Int, a=Int) = (b=1, a=2) in x",
      ["Duplicate label", "Duplicate label"],
    ),
    marked_with(
      "A repeated label after a missing one in a tuple is a duplicate, not a mismatch",
      "let x : (b=Int, a=Int) = (a=1, a=2) in x",
      ["Duplicate label", "Duplicate label"],
    ),
    marked_with(
      "The entries of a repeated label are in the places they are written in",
      {|let (a=x, a=y) : (b=String, a=Int) = (b="s", a=2) in x ++ "a"|},
      ["Duplicate label", "Duplicate label"],
    ),
    marked_with(
      "A repeated label does not move another label's entry",
      "let (c=z, a=x, a=y) : (b=Int, a=Int, c=Int) = (b=1, a=2, c=3) in x",
      ["Duplicate label", "Duplicate label"],
    ),
    marked_once(
      "A fix whose binder does not fit is marked once",
      "let x : Int = fix (f : Bool) -> true in x",
      "Expecting type Int but got inconsistent type Bool",
    ),
    marked_with(
      "A fix binder that does not fit in one part keeps ana for the others",
      {|let f : (Int, Bool) = fix (x : String, y) -> (x, "not_bool") in f|},
      [
        "Expecting type Bool but got inconsistent type String",
        "Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A fix binder with labels in another order keeps ana for the entries that fit",
      {|let f : (a=Int, b=Bool) = fix (x : (b=?, a=String)) -> (b="no", a="s") in f|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type (a=Int, b=Bool) but got inconsistent type (b=?, a=String)",
      ],
    ),
    marked_with(
      "A fix binder that does not fit within a list keeps ana for the rest",
      {|let f : [(Int, Bool)] = fix [(x : String, y)] -> [(x, "not_bool")] in f|},
      [
        "Expecting type Bool but got inconsistent type String",
        "Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A fix binder that does not fit within a polymorphic type keeps ana for the rest",
      {|let f : poly a -> (Int, a -> Bool) = fix (x : poly b -> (String, ?)) -> typfun c -> ("s", fun y -> "no") in f|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A fix binder that does not fit within a recursive type keeps ana for the rest",
      {|let x : rec t -> (Int, Bool) = fix (x : rec u -> (String, ?)) -> ("s", "no") in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A fix binder that does not fit within a constructor's argument keeps ana for the rest",
      {|let x : (+ A(Int, Bool) + B) = fix (x : (+ A(String, ?) + B)) -> A("s", "no") in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A fix binder with another constructor keeps ana for the constructors that fit",
      {|let x : (+ A(Int, Bool) + B) = fix (x : (+ C + A(Int, ?))) -> A(1, "no") in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type + A(Int, Bool) + B but got inconsistent type + C + A(Int, ?)",
      ],
    ),
    marks_by_sort(
      "A fix binder with an unknown constructor keeps ana for the constructors it leaves out",
      {|let x : (+ A(Int) + B(Bool)) = fix (x : (+ A(String) + ?)) -> B("no") in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type + A(Int) + B(Bool) but got inconsistent type + A(String) + ?",
      ],
    ),
    marks_by_sort(
      "A fix binder that does not fit within a recursive sum it writes out keeps ana for the rest",
      {|type T = A(Int, Bool) + B(T) in let x : T = fix (x : (+ A(String, ?) + B(?))) -> A("s", "no") in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A fix binder with labels where none are expected keeps ana for its entries",
      {|let x : (Int, Bool) = fix (x : (a=Int, b=?)) -> (a=1, b="no") in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Label: Unexpected label a; no labels were expected",
        "Label: Unexpected label b; no labels were expected",
      ],
    ),
    marks_by_sort(
      "A fix binder where a projected tuple type is expected keeps ana for the rest",
      {|type P = (a=(Int, Bool), b=Int) in let x : P..a = fix (x : (String, ?)) -> ("s", "no") in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A fix binder with a hole for a label keeps ana for the rest",
      {|let x : (a=(Int, Bool), b=Int) = fix (x : (?=(String, ?), b=Int)) -> (a=("s", "no"), b=1) in x|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marked_once(
      "A fix binder's unexpected label is all that is marked",
      "let p : (Int, Int) = fix (a=x, y) -> (1, 2) in p",
      "Unexpected label a; no labels were expected",
    ),
    marked_with(
      "A fix binder's unexpected labels are all that is marked, on recursive functions",
      {|let (even, odd) : (Int -> Bool, Int -> Bool) =
          fix (even=e, odd=o) ->
            (fun n -> if n == 0 then true else o(n - 1),
             fun n -> if n == 0 then false else e(n - 1)) in
        even(4)|},
      [
        "Unexpected label even; no labels were expected",
        "Unexpected label odd; no labels were expected",
      ],
    ),
    marks_by_sort(
      "A fix's body may write the expected labels where its binder does not",
      "let p : (a=Int, b=Int) = fix (a=x, c=y) -> (a=1, b=2) in p",
      [
        "Label: Unexpected label c; expecting labels a, b",
        "Pat: Missing label b; expecting labels a, b",
      ],
    ),
    marks_by_sort(
      "A fix's body may write the expected labels where its binder repeats one",
      "let p : (a=Int, b=Int) = fix (a=x, a=y) -> (a=1, b=2) in p",
      ["Label: Duplicate label", "Label: Duplicate label"],
    ),
    marks_by_sort(
      "A fix's body may write the expected labels where its binder has a malformed one",
      "let p : (a=Int, b=Int) = fix (1=x, b=y) -> (a=1, b=2) in p",
      ["Label: \"1\" isn't a valid token"],
    ),
    marks_by_sort(
      "A fix's body may write the expected labels where its binder has an empty one",
      "let p : (a=Int, b=Int) = fix (?=x, b=y) -> (a=1, b=2) in p",
      [],
    ),
    marks_by_sort(
      "A type on a fix binder's entry is kept beside its unexpected label",
      {|let p : (Int, Bool) = fix (a=x : String, y) -> ("s", "no") in p|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Label: Unexpected label a; no labels were expected",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A type on a fix binder's entry is kept beside an extra entry",
      {|let p : (a=Int, b=Bool) = fix (a=x : String, b=y, c=z) -> (a="s", b="no") in p|},
      [
        "Exp: Expecting type Bool but got inconsistent type String",
        "Label: Unexpected label c; expecting labels a, b",
        "Pat: Expecting a tuple of 2 elements but got 3 elements",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    unmarked(
      "A fix binder's elements written with different types leave the body's open",
      {|let p : [?] = fix [x : String, y : Bool] -> ["s", true] in p|},
    ),
    unmarked(
      "A fix binder's empty label leaves an open entry of the body open",
      {|let p : (?, Int) = fix (?=x, y) -> ("s", 1) in p|},
    ),
    marks_by_sort(
      "A tuple under a fix binder's unexpected label is expected of the body where the label is all that is wrong",
      "let p : (?, Int) = fix (a=(x, y), b=z) -> (1, 2) in p",
      [
        "Exp: Expecting type (?, ?) but got inconsistent type Int",
        "Label: Unexpected label a; no labels were expected",
        "Label: Unexpected label b; no labels were expected",
      ],
    ),
    marks_by_sort(
      "A type on a fix binder's entry is kept beside repeated labels where the expected type is open",
      "let p : (?, Int) = fix ((a=x : String, a=y), z) -> ((1, 2), 3) in p",
      [
        "Exp: Expecting type String but got inconsistent type Int",
        "Label: Duplicate label",
        "Label: Duplicate label",
      ],
    ),
    marks_by_sort(
      "A type on a fix binder's entry is kept beside an extra entry where the expected type is open",
      "let p : (?, Int) = fix (x : String, y, a=z, b=w) -> (1, 2) in p",
      [
        "Exp: Expecting type String but got inconsistent type Int",
        "Label: Unexpected label a; no labels were expected",
        "Label: Unexpected label b; no labels were expected",
        "Pat: Expecting a tuple of 2 elements but got 4 elements",
      ],
    ),
    marks_by_sort(
      "A type on a fix binder's element is kept beside one with repeated labels",
      {|let p : ? = fix [(a=x, a=y), (z : Int, w)] -> [("s", 2)] in p|},
      [
        "Exp: Expecting type Int but got inconsistent type String",
        "Label: Duplicate label",
        "Label: Duplicate label",
      ],
    ),
    marks_by_sort(
      "A type on a fix binder's entry is kept where a recursive type is expected",
      {|let p : (rec A -> (Int, Bool, [A])) = fix (x : String, y, z) -> ("s", 3, []) in p|},
      [
        "Exp: Expecting type Bool but got inconsistent type Int",
        "Typ: Expecting type Int but got inconsistent type String",
      ],
    ),
    marks_by_sort(
      "A type on a fix binder's element is kept where a recursive type is expected",
      {|let p : (rec A -> [(Int, A)]) = fix [(x : String, y)] -> [("s", [])] in p|},
      ["Typ: Expecting type Int but got inconsistent type String"],
    ),
    types_of(
      "A case arm typed at its pattern's module path has what the path means outside the arm",
      {|case { type T = Int; let v = 1 } | m => (m.v : m.T) end|},
      fun
      | Match(_) => true
      | _ => false,
      ~syn=T.int(),
      ~elab_syn=T.int(),
    ),
    types_of(
      "A case arm whose member is typed at its module's type has what that type means outside the arm",
      {|case { type T = Int; let v : T = 1 } | m => m.v end|},
      fun
      | Match(_) => true
      | _ => false,
      ~syn=T.int(),
      ~elab_syn=T.int(),
    ),
    ascriptions(
      "A case arm typed at its pattern's module path is not ascribed again",
      "case { type T = Int } | m => (fun (x : m.T) -> x) end",
      0,
    ),
    types_of(
      "A function's syn type keeps its body's error",
      "let f : Int -> Bool = fun x -> x + 1 in f",
      fun
      | Fun(_) => true
      | _ => false,
      ~syn=T.(arrow(int(), int())),
      ~elab_syn=T.(arrow(int(), bool())),
    ),
    types_of(
      "An if whose branches disagree has the type its branches were settled to",
      {|let r : Int = if true then 1 else "s" in r|},
      fun
      | If(_) => true
      | _ => false,
      ~syn=T.int(),
      ~elab_syn=T.int(),
    ),
    types_of(
      "An if whose branches agree on the wrong type keeps that type",
      {|let r : Int = if true then "a" else "b" in r|},
      fun
      | If(_) => true
      | _ => false,
      ~syn=T.string(),
      ~elab_syn=T.int(),
    ),
    types_of(
      "A list whose elements disagree has the type its elements were settled to",
      {|let xs : [Int] = [1, "s"] in xs|},
      fun
      | ListLit(_) => true
      | _ => false,
      ~syn=T.(list(int())),
      ~elab_syn=T.(list(int())),
    ),
    types_of(
      "Parentheses pass up the syn type of what they enclose",
      "((a=1, b=1)) : Int",
      fun
      | Parens({ term: Parens(_), _ }) => true
      | _ => false,
      ~syn=T.(prod_entries([labeled("a", int()), labeled("b", int())])),
      ~elab_syn=T.int(),
    ),
    ascriptions(
      "Branches of an if that do not meet are each cast to ?",
      {|if true then 1 else "a"|},
      2,
    ),
    ascriptions(
      "Branches of a case that do not meet are each cast to ?",
      {|case 1 | 0 => true | _ => "a" end|},
      2,
    ),
    ascriptions(
      "An annotation does not repeat the ascription inside its parentheses",
      "(1, 2) : (Int, Int, Int)",
      1,
    ),
    ascriptions_exp(
      "An annotation does not repeat the ascription inside a projector",
      lazy(
        Exp.fresh(
          Asc(
            Exp.fresh(
              Projector(
                {
                  kind: Fold,
                  model: "",
                },
                parse_exp("(1, 2)"),
              ),
            ),
            T.(prod([int(), int(), int()])),
          ),
        )
      ),
      1,
    ),
    ascribes_constructor(
      "A constructor that does not fit is ascribed where it is marked",
      "type T = A + B in let x : Int = A in x",
      "A",
    ),
    ascribes_var(
      "A module used where a value is expected keeps its ascription",
      "module M = { let x = 1 } in M + 1",
      "M",
    ),
    unmarked("A hole stands as a label in a pattern", "let (?=x) = ? in x"),
    unmarked("A hole stands as a label in a tuple", "(?=1)"),
    unmarked("A labeled pattern binds its value", "let (a=x) = (a=1) in x"),
    marks_by_sort(
      "A literal too big for its integer type is a bad token in a pattern",
      "use SInt in case ? | 99999999999999999999999 => 1 | _ => 2 end",
      ["Pat: \"99999999999999999999999\" isn't a valid token"],
    ),
    marks_by_sort(
      "A token that is no pattern is marked in a pattern",
      "let $ = 1 in 1",
      ["Pat: \"$\" isn't a valid token"],
    ),
    unmarked(
      "Literal patterns take the integer type in use",
      "use SInt in case 1 | 1 => 1 | _ => 2 end",
    ),
    unmarked(
      "Literal patterns can be naturals",
      "use Nat in case 1 | 1 => 1 | _ => 2 end",
    ),
    parens_enclose(
      "Parentheses around a tuple type are drawn with it",
      "let x : (Int, Int) = (1, 2) in x",
      ~tuple=(info: Info.t) =>
      switch (info) {
      | InfoTyp({ user_term: outer, _ }) =>
        switch (Typ.written_term(outer)) {
        | Parens(inner) =>
          switch (Typ.written_term(inner)) {
          | Prod(_) => Some((Typ.rep_id(outer), Typ.rep_id(inner)))
          | _ => None
          }
        | _ => None
        }
      | InfoExp(_)
      | InfoPat(_)
      | InfoDrv(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoHyp(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | Secondary(_) => None
      }
    ),
    refines(
      "Refinement keeps the part of a tuple that conflicts",
      ~ana=T.(prod([int(), unknown(Internal)])),
      ~syn=T.(prod([bool(), string()])),
      T.(prod([bool(), string()])),
    ),
    refines(
      "Refinement pairs a tuple's entries by label, in the order syn is written in",
      ~ana=
        T.(
          prod_entries([
            labeled("a", int()),
            Unlabeled(string()),
            labeled("b", bool()),
          ])
        ),
      ~syn=
        T.(
          prod_entries([
            labeled("b", unknown(Internal)),
            labeled("a", string()),
            Unlabeled(unknown(Internal)),
          ])
        ),
      T.(
        prod_entries([
          labeled("b", bool()),
          labeled("a", string()),
          Unlabeled(string()),
        ])
      ),
    ),
    refines(
      "Refinement leaves an entry whose label ana does not have as it is",
      ~ana=T.(prod_entries([labeled("a", int()), labeled("b", bool())])),
      ~syn=
        T.(
          prod_entries([
            labeled("c", unknown(Internal)),
            labeled("a", string()),
          ])
        ),
      T.(
        prod_entries([
          labeled("c", unknown(Internal)),
          labeled("a", string()),
        ])
      ),
    ),
    refines(
      "Refinement reaches inside a shared label",
      ~ana=T.(prod_entries([labeled("a", prod([int(), int()]))])),
      ~syn=
        T.(
          prod_entries([labeled("a", prod([bool(), unknown(Internal)]))])
        ),
      T.(prod_entries([labeled("a", prod([bool(), int()]))])),
    ),
    refines(
      "Refinement reaches both sides of an arrow",
      ~ana=T.(arrow(int(), int())),
      ~syn=T.(arrow(bool(), unknown(Internal))),
      T.(arrow(bool(), int())),
    ),
    refines(
      "Refinement reaches the elements of a list",
      ~ana=T.(list(prod([int(), int()]))),
      ~syn=T.(list(prod([bool(), unknown(Internal)]))),
      T.(list(prod([bool(), int()]))),
    ),
    refines(
      "Refinement reaches the body of a polymorphic type, under the binder syn is written with",
      ~ana=T.(poly(TP.var("a"), prod([int(), var("a")]))),
      ~syn=T.(poly(TP.var("b"), prod([bool(), unknown(Internal)]))),
      T.(poly(TP.var("b"), prod([bool(), var("b")]))),
    ),
    refines(
      "Refinement goes through a recursive type by its head",
      ~ana=T.(rec_(TP.var("a"), prod([int(), var("a")]))),
      ~syn=T.(rec_(TP.var("b"), prod([bool(), unknown(Internal)]))),
      T.(prod([bool(), rec_(TP.var("a"), prod([int(), var("a")]))])),
    ),
    refines_written(
      "Refinement pairs a sum's arguments by constructor, in the order syn is written in",
      ~ana="+ A(Int, Int) + B(Int) + C(Bool)",
      ~syn="+ C(?) + A(Bool, ?) + B(?)",
      "C(Bool) + A((Bool, Int)) + B(Int)",
    ),
    refines_written(
      "Refinement leaves a constructor ana does not have as it is, and adds none",
      ~ana="+ A(Int) + B(Int)",
      ~syn="+ C(?) + A(?)",
      "C(?) + A(Int)",
    ),
    refines_written(
      "Refinement leaves a constructor with an argument on one side only as it is",
      ~ana="+ A + B(Int) + C(Int)",
      ~syn="+ A(?) + B + C(?)",
      "A(?) + B + C(Int)",
    ),
    refines_written(
      "Refinement reads syn's unknown constructor as those only ana has",
      ~ana="+ A(Int) + B(Int) + C",
      ~syn="+ ? + D(?) + A(Bool)",
      "D(?) + A(Bool) + B(Int) + C",
    ),
    refines_written(
      "Refinement keeps an unknown constructor that both have",
      ~ana="+ A(Int) + B(Int) + ?",
      ~syn="+ A(Bool) + ?",
      "A(Bool) + B(Int) + ?",
    ),
    refines_written(
      "Refinement does not take an unknown constructor from ana",
      ~ana="+ A(Int, Int) + ?",
      ~syn="+ A(Bool, ?) + B(?)",
      "A((Bool, Int)) + B(?)",
    ),
    refines_written(
      "Refinement reads each repeat of a constructor against ana's first",
      ~ana="+ A(Int, Int) + A(String, String) + B",
      ~syn="+ A(Bool, ?) + B + A(?, Bool)",
      "A((Bool, Int)) + B + A((Int, Bool))",
    ),
    refines_written(
      "Refinement reads a recursive ana as its unrolling",
      ~ana="rec t -> (Int, [t])",
      ~syn="(Bool, [(?, ?)])",
      "(Bool, [rec t -> (Int, [t])])",
    ),
    refines_written(
      "Refinement reads a recursive syn as its unrolling",
      ~ana="(Int, [(Int, Bool)])",
      ~syn="rec t -> (?, [(Bool, ?)])",
      "(Int, [(Bool, Bool)])",
    ),
    refines_written(
      "Refinement reads into the arguments of one type function",
      ~ana="Either(Int, (Int, Bool))",
      ~syn="Either(String, (?, ?))",
      "Either(String, (Int, Bool))",
    ),
    refines_written(
      "Refinement keeps the arguments of another type function",
      ~ana="Either(Int, Bool)",
      ~syn="Option(?)",
      "Option(?)",
    ),
    refines_written(
      "Refinement reads a type function's application as what it stands for",
      ~ana="+ None + Some((Int, Bool))",
      ~syn="Option((String, ?))",
      "None + Some((String, Bool))",
    ),
    refines_written(
      "Refinement reads under several binders at once, their names in another order",
      ~ana="poly a, b -> (a, b, Int)",
      ~syn="poly b, a -> (Bool, ?, ?)",
      "poly b, a -> (Bool, a, Int)",
    ),
    refines_written(
      "Refinement keeps a type that binds another number of variables",
      ~ana="poly a, b -> (a, Int)",
      ~syn="poly a -> (a, ?)",
      "poly a -> (a, ?)",
    ),
    test_case(
      "Growth is reachable through the first call",
      `Quick,
      () => {
        let ctx = Builtins.ctx_init(Some(Int));
        let grows = text =>
          Typ.grows(ctx, Typ.resolve_vars(ctx, parse_typ(text)));
        check(
          bool,
          "a new argument",
          true,
          grows("(rec P -> abs a -> (a, P([a])))(Int)"),
        );
        check(
          bool,
          "the same argument",
          false,
          grows("(rec P -> abs a -> (a, P(a)))(Int)"),
        );
      },
    ),
    refines_written(
      "Refinement ends where a type function calls itself at a growing argument",
      ~ana="(rec P -> abs a -> + E + C(Int, a, P((a, a))))(Int)",
      ~syn="(rec Q -> abs a -> + E + C(Bool, a, Q((a, a))))(Int)",
      "(rec Q -> abs a -> E + C((Bool, a, Q((a, a)))))(Int)",
    ),
    refines_written(
      "Refinement keeps a recursive syn that it does not change",
      ~ana="(Int, [Int])",
      ~syn="rec t -> (Bool, [t])",
      "rec t -> (Bool, [t])",
    ),
    refines_written(
      "Refinement ends where two recursive types unroll in turn",
      ~ana="rec t -> (Int, Int, [t])",
      ~syn="(Bool, ?, rec u -> [(Bool, ?, u)])",
      "(Bool, Int, rec u -> [(Bool, ?, u)])",
    ),
    refines_written(
      "Refinement reads a hole for a label as the label it is matched with",
      ~ana="(a=(Int, Int), b=Int)",
      ~syn="(?=(Bool, ?), b=Int)",
      "(a=(Bool, Int), b=Int)",
    ),
    refines_written(
      "Refinement keeps the labels of entries where none are expected",
      ~ana="(Int, (Int, Bool))",
      ~syn="(a=?, b=(String, ?))",
      "(a=Int, b=(String, Bool))",
    ),
    refines_written(
      "Refinement leaves an entry without the label that is expected unlabeled",
      ~ana="(a=(Int, Bool), b=Int)",
      ~syn="((String, ?), b=?)",
      "((String, Bool), b=Int)",
    ),
    refines_written(
      "Refinement leaves entries with different labels as they are",
      ~ana="(a=(Int, Int), b=Int)",
      ~syn="(c=(Bool, ?), b=?)",
      "(c=(Bool, ?), b=Int)",
    ),
    refines(
      "Refinement leaves a type of another form as it is",
      ~ana=T.int(),
      ~syn=T.bool(),
      T.bool(),
    ),
    misfit(
      "Only the constructor argument that does not fit is marked",
      ~ana="(+ A(Int) + B)",
      ~ann="(+ A(String) + B)",
      ~on="String",
      inconsistent(~expected="Int", ~got="String"),
    ),
    ...List.map(
         ~f=misfit_whole,
         [
           ("Int", "Int", "Int"),
           ("[Int]", "[Int]", "[Int]"),
           ("Int -> Int", "Int -> Int", "Int -> Int"),
           ("(Int, Int)", "Int, Int", "(Int, Int)"),
           ("(+ A + B)", "+ A + B", "+ A + B"),
           ("T", "T", "T"),
           ("rec A -> [A]", "rec A -> [A]", "rec A -> [A]"),
           ("poly A -> A", "poly A -> A", "poly A -> A"),
           /* A signature is shown as written: it is the type of a module,
              not the labeled tuple type of its members. */
           ("{ let x : Int }", "{ let x:Int }", "{ let x:Int }"),
         ],
       ),
  ]
  @ [
    /* The label is marked, and the type under it is what does not fit. */
    marks_by_sort(
      "A type of another form is marked within its label",
      "let x : Bool = (? : (a=Int)) in 1",
      [
        "Label: Unexpected label a; no labels were expected",
        "Typ: Expecting type Bool but got inconsistent type Int",
      ],
    ),
    other_marks_on_a_typ,
    ...List.map(
         ~f=misfit_marks,
         [
           (
             "(+ A(Int) + B)",
             "(+ A + B)",
             [
               "Typ: Expecting type + A(Int) + B but got inconsistent type + A + B",
             ],
           ),
           (
             "(+ A + B)",
             "(+ A(Int) + B)",
             [
               "Typ: Expecting type + A + B but got inconsistent type + A(Int) + B",
             ],
           ),
           (
             "(+ A + B(Int) + C(Int))",
             "(+ A(Int) + B(Int) + C(Int))",
             [
               "Typ: Expecting type + A + B(Int) + C(Int) but got inconsistent type + A(Int) + B(Int) + C(Int)",
             ],
           ),
           (
             "(+ A(Int) + B)",
             "(+ A(Int) + C)",
             [
               "Typ: Expecting type + A(Int) + B but got inconsistent type + A(Int) + C",
             ],
           ),
           (
             "(+ A + [Int])",
             "(+ A(Int) + [Int])",
             [
               "Typ: Expected a constructor, found type [Int]",
               "Typ: Expected a constructor, found type [Int]",
               "Typ: Expecting type + A + [Int] but got inconsistent type + A(Int) + [Int]",
             ],
           ),
           (
             "(rec A -> [Int])",
             "(rec Int -> [String])",
             [
               "TPat: Can't shadow type Int",
               "Typ: Expecting type rec A -> [Int] but got inconsistent type rec Int -> [String]",
             ],
           ),
           (
             "(rec A -> [Int])",
             "(rec A -> [String])",
             ["Typ: Expecting type Int but got inconsistent type String"],
           ),
           (
             "(rec Y -> [(Int, X)])",
             "(rec X -> [(String, X)])",
             [
               "Typ: Expecting type Int but got inconsistent type String",
               "Typ: Type variable X is not bound",
             ],
           ),
           (
             "(rec ? -> [Int])",
             "(rec A -> [String])",
             ["Typ: Expecting type Int but got inconsistent type String"],
           ),
           (
             "(rec ? -> [(Int, A)])",
             "(rec A -> [(String, A)])",
             [
               "Typ: Expecting type Int but got inconsistent type String",
               "Typ: Type variable A is not bound",
             ],
           ),
           (
             "(rec A -> [Int])",
             "(rec ? -> [String])",
             ["Typ: Expecting type Int but got inconsistent type String"],
           ),
           (
             "(rec A -> [(Int, A)])",
             "(rec ? -> [(String, ?)])",
             [
               "Typ: Expecting type rec A -> [(Int, A)] but got inconsistent type rec ? -> [(String, ?)]",
             ],
           ),
           (
             "(rec ? -> [Int])",
             "(rec ? -> [String])",
             ["Typ: Expecting type Int but got inconsistent type String"],
           ),
         ],
       ),
  ]
  @ List.map(
      [
        "select_labels((a=1, b=2), a)",
        "project_labels((a=1, b=2), 1, a)",
        "select_labels((a=1, b=2), ?)",
        "omit_labels(?, 1)",
        "omit_labels(x=f, `x`)",
        "group_by_label(table=[(a=1, b=2)], `a`)",
        "group_by_label([(a=1, b=2)], a)",
      ],
      ~f=p =>
      self_typed("The arguments of a label builtin: " ++ p, p)
    )
  @ List.map(
      ~f=p => self_typed("Elaboration synthesizes: " ++ p, p),
      programs,
    )
  @ List.map(
      ~f=p => self_typed("A fix's elaboration synthesizes: " ++ p, p),
      fixes,
    )
  @ List.map(
      ~f=p => ids_stable("Elaboration ids persist: " ++ p, p),
      programs,
    ),
);
