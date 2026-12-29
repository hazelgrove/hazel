/* Types keep the names they were given: how the types of a program's members
   are shown inside a module, outside it, and where it is out of scope
   (docs/modules.md). */
open Language;
open Test_Statics_Prelude;

let one_line = (s: string): string =>
  String.split_lines(s)
  |> List.map(~f=String.strip)
  |> String.concat(~sep=" ");

/* [ty] as a message shows it where [ctx] is in scope */
let shown = (ctx: Ctx.t, ty: Typ.t): string =>
  Haz3lcore.ErrorPrint.Print.typ_among(ctx, [ty], ty) |> one_line;

let printed = (e: Exp.t): string =>
  Haz3lcore.ErrorPrint.Print.term(Exp(e)) |> one_line;

/* The types shown for the expressions of [source] printed as [exp] */
let types_of = (map: Statics.Map.t, exp: string): list(string) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp({ user_term, elab_syn_ty, ctx, _ })
        when String.equal(printed(user_term), exp) => [
        shown(ctx, elab_syn_ty),
        ...acc,
      ]
    | InfoExp(_)
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | InfoDrv(_)
    | Secondary(_) => acc
    }
  )
  |> List.dedup_and_sort(~compare=String.compare);

/* [source] has the errors [errors], in any order, and shows each expression
   of [types] with the type beside it and itself with [whole]. */
let check = (~errors=[], ~whole=?, ~value=?, name, source, types) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(source);
      let (infos, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
      let found = List.map(~f=one_line, Haz3lcore.ErrorPrint.all(infos));
      Alcotest.(check(list(string), "errors in " ++ source, errors, found));
      let whole =
        Option.to_list(whole) |> List.map(~f=ty => (printed(exp), ty));
      List.iter(types @ whole, ~f=((e, ty)) =>
        Alcotest.(
          check(
            list(string),
            "type of " ++ e ++ " in " ++ source,
            [ty],
            types_of(infos, e),
          )
        )
      );
      Option.iter(value, ~f=value =>
        Alcotest.(
          check(
            Test_Evaluator_Prelude.dhexp_typ,
            "value of " ++ source,
            parse_exp(value),
            Test_Evaluator_Prelude.evaluate(elab),
          )
        )
      );
    },
  );

/* ===== The programs of the design whose types are visible ===== */

let counter_sig = "{ type T = Int; let start : T; let next : T -> T; let read : T -> Int }";
/* As a message shows it */
let counter_shown = "{ type T = Int; let start:T; let next:T -> T; let read:T -> Int }";
let counter = "{ type T = Int; let start = 0; let next(n) = n + 1; let read(n) = n }";

type form = {
  described: string,
  /* What comes before the program */
  prelude: string,
  /* The signature, as written after a colon */
  signature: string,
  /* The keyword binding a module, and its name for one written [A] */
  keyword: string,
  named: string => string,
};

let forms =
  List.concat_map(
    [
      ("signature in place", "", counter_sig),
      (
        "signature named",
        "type Counter = " ++ counter_sig ++ " in ",
        "Counter",
      ),
    ],
    ~f=((written, prelude, signature)) =>
    [
      {
        described: written ++ ", module",
        prelude,
        signature,
        keyword: "module",
        named: Fn.id,
      },
      {
        described: written ++ ", let",
        prelude,
        signature,
        keyword: "let",
        named: String.lowercase,
      },
    ]
  );

let design_tests =
  List.concat_map(
    forms,
    ~f=({ described, prelude, signature, keyword, named }) => {
      let (a, b, c, o, p, i) = (
        named("A"),
        named("B"),
        named("C"),
        named("Other"),
        named("P"),
        named("Inner"),
      );
      let bind = (name, def) => sprintf("%s %s = %s", keyword, name, def);
      let bind_a =
        sprintf(
          "%s%s %s : %s = %s in ",
          prelude,
          keyword,
          a,
          signature,
          counter,
        );
      let bind_other =
        sprintf("%s %s : %s = %s in ", keyword, o, signature, counter);
      let check = (~whole=?, ~value=?, name, source, types) =>
        check(
          ~whole?,
          ~value?,
          name ++ " (" ++ described ++ ")",
          source,
          types,
        );
      [
        check(
          "A module under a second name",
          bind_a
          ++ bind(b, a)
          ++ sprintf(" in %s.read(%s.next(%s.start))", b, a, b),
          [
            (b ++ ".read", b ++ ".T -> Int"),
            (a ++ ".next", sprintf("%s.T -> %s.T", a, a)),
            (b ++ ".start", b ++ ".T"),
          ],
          ~whole="Int",
          ~value="1",
        ),
        check(
          "A module in a module",
          bind_a
          ++ bind(p, "{ " ++ bind(i, a) ++ " }")
          ++ sprintf(" in %s.read(%s.%s.start)", a, p, i),
          [(sprintf("%s.%s.start", p, i), sprintf("%s.%s.T", p, i))],
          ~whole="Int",
          ~value="0",
        ),
        check(
          "A function's parameter under a second name",
          bind_a
          ++ sprintf(
               "(fun (m : %s) -> let n = m in m.read(n.start))(%s)",
               signature,
               a,
             ),
          [("n.start", "n.T"), ("m.read", "m.T -> Int")],
          ~whole="Int",
          ~value="0",
        ),
        check(
          "A function's result leaves the parameter's scope",
          sprintf("%sfun (m : %s) -> m.next", prelude, signature),
          [("m.next", "m.T -> m.T")],
          ~whole=counter_shown ++ " -> Int -> Int",
        ),
        check(
          "A branch",
          bind_a
          ++ bind_other
          ++ sprintf(
               "let m = if true then %s else %s in m.read(m.start)",
               a,
               o,
             ),
          [("m.start", "m.T"), ("m.read", "m.T -> Int")],
          ~whole="Int",
          ~value="0",
        ),
        check(
          "A list",
          bind_a ++ bind_other ++ sprintf("[%s, %s]", a, o),
          [],
          ~whole="[" ++ counter_shown ++ "]",
        ),
        check(
          "A function that returns a module",
          sprintf(
            "%slet make : Int -> %s = fun n -> { type T = Int; let start = n; let next(n) = n + 1; let read(n) = n } in ",
            prelude,
            signature,
          )
          ++ bind(c, "make(1)")
          ++ sprintf(" in (%s.read(%s.start), make(1).start)", c, c),
          [(c ++ ".start", c ++ ".T"), ("make(1).start", "Int")],
          ~whole="(Int, Int)",
          ~value="(1, 1)",
        ),
        check(
          "A tuple pattern",
          bind_a
          ++ sprintf("let (b, n) = (%s, 1) in b.next(%s.start) + n", a, a),
          [("b.next", "b.T -> b.T")],
          ~whole="Int",
          ~value="2",
        ),
        check(
          "An annotated second name",
          bind_a
          ++ sprintf("let c : %s = %s in %s.read(c.start)", signature, a, a),
          [("c.start", "c.T")],
          ~whole="Int",
          ~value="0",
        ),
        check(
          "A value that leaves the second name's scope",
          bind_a
          ++ "let x = ("
          ++ bind(b, a)
          ++ sprintf(" in %s.start) in x", b),
          [("x", a ++ ".T")],
          ~value="0",
        ),
      ];
    },
  );

/* ===== The three places the design's table shows a type in ===== */

let stack = "module Stack = { type T = [Int]; let push : (Int, T) -> T = fun (x, s) -> x :: s; let again = push } in ";

let place_tests = [
  check(
    "Inside the module, by its name; outside, through the module",
    stack ++ "(Stack.push, Stack.again)",
    [
      ("push", "(Int, T) -> T"),
      ("Stack.push", "(Int, Stack.T) -> Stack.T"),
      (
        "(Stack.push, Stack.again)",
        "((Int, Stack.T) -> Stack.T, (Int, Stack.T) -> Stack.T)",
      ),
    ],
  ),
  check(
    "In the module's signature, by its name",
    stack ++ "Stack",
    [
      (
        "Stack",
        "{ type T = [Int]; let push:(Int, T) -> T; let again:(Int, T) -> T }",
      ),
    ],
  ),
  check(
    "Where the module is out of scope, its definition",
    "let p = (" ++ stack ++ "Stack.push) in p",
    [("p", "(Int, [Int]) -> [Int]")],
  ),
  check(
    "The definition is the one written, an alias in scope kept",
    "type Num = Int in let x = (module M = { type T = Num; let a : T = 1 } in M.a) in x",
    [("x", "Num")],
  ),
  check(
    "A module in a module",
    "module P = { module Q = { module R = { type T = Bool; let x : T = true } } } in P.Q.R.x",
    [("P.Q.R.x", "P.Q.R.T")],
  ),
  check(
    "A sub-module's member typed by the outer module's type",
    "module P = { type T = Int; module Q = { let x : T = 1 } } in P.Q.x",
    [("P.Q.x", "P.T"), ("P.Q", "{ let x:P.T }")],
  ),
  check(
    "A path rooted at a shadowed module is not shown as the newer one's",
    "module M = { type T = Int; let x : T = 1 } in let a = M.x in module M = { type T = Bool } in a",
    [("a", "Int")],
  ),
];

/* ===== Naming a type loses no error and no type ===== */

let agreement_tests = [
  check(
    "The function check behind == reads a member's path",
    "module M = { type T = Int -> Int; let f : T = fun x -> x } in [M.f] == []",
    [("M.f", "M.T")],
    ~errors=[
      "Error in term: [M.f] == [] Nature of error: Values of type [M.T] cannot be compared: the function type Int -> Int has no equality",
    ],
  ),
  check(
    "A module in a labeled tuple has no path, so its members stand alone",
    "let p = (a={ type T = Int; let x : T = 1 }) in p.a.x",
    [("p.a.x", "Int")],
    ~whole="Int",
  ),
  check(
    "A path through an earlier type member, in a module",
    "module M = { type S = { type U = Int }; let y : S.U = 1 } in M.y",
    [("M.y", "M.S.U")],
  ),
  check(
    "A path through an earlier type member, in a signature",
    "fun (m : { type A = Int; type S = { type U = [A] }; let x : S.U }) -> m.x",
    [("m.x", "m.S.U")],
  ),
  check(
    "A field of an earlier type member",
    "fun (m : { type R = (a=Int, b=Bool); let x : R.a }) -> m.x",
    [("m.x", "m.R.a")],
  ),
  check(
    "An extension of an earlier type member",
    "fun (m : { type R = (a=Int); let x : R ... (b=Bool) }) -> m.x",
    [("m.x", "m.R ... (b=Bool)")],
  ),
];

/* ===== A mention of a type member prints as the member does ===== */

let print_tests = {
  let test = (name, source, expected) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        let (_, elab) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp(source),
          );
        Alcotest.(check(string))(source, expected, printed(elab));
      },
    );
  [
    test(
      "A later type member already binds a mention in a definition",
      "typfun T -> (? : { type U = T; type T = Int; let y : U; let z : T })",
      "typfun T -> (?:{ type U = T; type T = Int; let y:U; let z:T })",
    ),
    test(
      "A nonrec definition can refer to the outer variable instead",
      "typfun T -> (? : { type nonrec U = T; type T = Int; let y : U; let z : T })",
      "typfun T1 -> (?:{ type nonrec U = T1; type T = Int; let y:U; let z:T })",
    ),
    test(
      "Not where a binder inside has that name too",
      "typfun T -> (? : { type U = (poly T -> T); type T = Int; let x : T })",
      "typfun T -> (?:{ type U = poly T -> T; type T = Int; let x:T })",
    ),
    test(
      "Where it is used in a signature in another",
      "typfun T -> (? : { let m : { let x : T }; type T = Int; let y : T })",
      "typfun T1 -> (?:{ let m:{ let x:T1 }; type T = Int; let y:T })",
    ),
    test(
      "Where the member is a type function with a parameter of its name",
      "typfun T -> (? : { let a : T; type T(T) = [T]; let x : T(Bool) })",
      "typfun T1 -> (?:{ let a:T1; type T = abs T -> [T]; let x:T(Bool) })",
    ),
  ];
};

let tests = (
  "Statics.TypeNames",
  place_tests @ agreement_tests @ print_tests @ design_tests,
);
