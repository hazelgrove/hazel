open Alcotest;
open Language;

let ctx = Builtins.ctx_init(Some(Int));

let parse = (code: string): SyntaxTerm.Exp.t =>
  switch (Haz3lcore.Parser.to_term(code, ~root=Exp)) {
  | Some(e) => e
  | None => failf("did not parse: %s", code)
  };

/* The elaborated program, with statics' type for it */
let elaborate = (code: string): (Exp.t, Ty.t) => {
  let e = parse(code);
  let (info_map, elab) = Statics.mk(CoreSettings.on, ctx, e);
  switch (Statics.Map.ty_of(IdTagged.rep_id(e), info_map)) {
  | Some(ty) => (elab, ty)
  | None => failf("no statics for: %s", code)
  };
};

let check_ty = (msg, expected: string, ty: Ty.t) =>
  check(string, msg, expected, Ty.pretty_print(ty));

/* A well-typed program's elaboration has the type statics gave it */
let agrees_with_statics = (name: string, code: string) =>
  test_case(
    name,
    `Quick,
    () => {
      let (elab, ty) = elaborate(code);
      check_ty(code, Ty.pretty_print(ty), InternalTyping.ty(ctx, elab));
    },
  );

/* The id of the first variable named [x] in [d] */
let var_id = (x: string, d: Exp.t): Id.t =>
  switch (
    List.find_map(Any.subterms(Exp(d)), ~f=any =>
      switch (any) {
      | Exp({term: Var(y), _} as e) when String.equal(Var.to_string(y), x) =>
        Some(Exp.rep_id(e))
      | _ => None
      }
    )
  ) {
  | Some(id) => id
  | None => failf("no variable %s", x)
  };

let tests = (
  "InternalTyping",
  [
    agrees_with_statics("A literal", "1 + 2"),
    agrees_with_statics("An annotated function", "fun (x : Int) -> x + 1"),
    agrees_with_statics(
      "An application of a let-bound function",
      "let f = fun (x : Int) -> x > 1 in f(2)",
    ),
    agrees_with_statics(
      "A match over a list",
      "case [1, 2] | [] => 0 | x :: _ => x end",
    ),
    agrees_with_statics("A labeled tuple", {|(a=1, b="x")|}),
    agrees_with_statics(
      "A polymorphic function applied to a type",
      "let id = typfun A -> fun (y : A) -> y in id@<Bool>",
    ),
    test_case("A well-typed program's result has no failing casts", `Quick, () =>
      List.iter(
        [
          {|type Shape = + Circle(Float) + Rect(Float, Float) in
let area : Shape -> Float = fun s -> case s
  | Circle(r) => 3.14 *. r *. r
  | Rect(w, h) => w *. h end in
(area(Rect(2., 3.)), (Circle(1.) : Shape), [Circle(2.)])|},
          "let id = typfun A -> fun (y : A) -> y in (id@<Int>(1), id@<Bool>)",
          {|let f : (a=Int, b=String) -> Int = fun (a=x, b=_) -> x in f((a=1, b="s"))|},
          "let rec_len : [Int] -> Int = fun xs -> case xs | [] => 0 | _ :: t => 1 + rec_len(t) end in rec_len([1, 2])",
          "module M = { let k : Int = 7 } in M.k",
          "type T = rec X -> + Leaf(Int) + Node(X, X) in Node(Leaf(1), Leaf(2))",
          "let f = fun x -> x in f(1)",
        ],
        ~f=code => {
          let result = Test_Evaluator_Prelude.parse_and_evaluate(code);
          check(
            list(Alcotest.testable(Id.pp, Id.equal)),
            code,
            [],
            InternalTyping.failed_casts(InternalTyping.mk(ctx, result)),
          );
        },
      )
    ),
    test_case(
      "A failing cast in a result is reported at what it casts",
      `Quick,
      () => {
        let result =
          Test_Evaluator_Prelude.parse_and_evaluate({|(1 : Int, "s" : Int)|});
        let strings =
          List.filter_map(Any.subterms(Exp(result)), ~f=any =>
            switch (any) {
            | Exp({term: Atom(String(_)), _} as e) => Some(Exp.rep_id(e))
            | _ => None
            }
          );
        check(int, "the result has the string", 1, List.length(strings));
        check(
          list(Alcotest.testable(Id.pp, Id.equal)),
          "the string, not the int",
          strings,
          InternalTyping.failed_casts(InternalTyping.mk(ctx, result)),
        );
      },
    ),
    test_case(
      "A variable has its binder's type",
      `Quick,
      () => {
        let (elab, _) = elaborate("fun (x : Int) -> x + 1");
        let m = InternalTyping.mk(ctx, elab);
        switch (InternalTyping.ty_of(var_id("x", elab), m)) {
        | Some(ty) => check_ty("x", "Int", ty)
        | None => fail("x is untyped")
        };
      },
    ),
    test_case(
      "A binder has the type it matches",
      `Quick,
      () => {
        let (elab, _) = elaborate("let (a, b) = (1, true) in a");
        let m = InternalTyping.mk(ctx, elab);
        let binder =
          List.find_map(Any.subterms(Exp(elab)), ~f=any =>
            switch (any) {
            | Pat({term: Var(y), _} as p)
                when String.equal(Var.to_string(y), "b") =>
              Some(Pat.rep_id(p))
            | _ => None
            }
          );
        switch (Option.bind(binder, ~f=id => InternalTyping.ty_of(id, m))) {
        | Some(ty) => check_ty("b", "Bool", ty)
        | None => fail("b is untyped")
        };
      },
    ),
    test_case(
      "A binder closes its variables' uses",
      `Quick,
      () => {
        let (elab, _) = elaborate("fun (x : Int) -> x + 1");
        let m = InternalTyping.mk(ctx, elab);
        let free = id =>
          CoCtx.has_any(
            InternalTyping.co_ctx_of(id, m),
            [Var.of_literal("x")],
          );
        check(bool, "x is free in its use", true, free(var_id("x", elab)));
        check(
          bool,
          "x is bound by the function",
          false,
          free(Exp.rep_id(elab)),
        );
      },
    ),
    test_case(
      "A closure's variable has its environment value's type",
      `Quick,
      () => {
        let env =
          Environment.extend(
            Environment.empty,
            (Var.of_literal("y"), IdTagged.FreshGrammar.Exp.string("s")),
          );
        let body = Test_Evaluator_Prelude.elaborate(parse("y"));
        let closure = Exp.fresh(Closure(env, body));
        check_ty("y", "String", InternalTyping.ty(ctx, closure));
      },
    ),
    /* Each use of a closure's variable used to re-type its value: this
       took 18s before environment types were cached, 13ms after */
    test_case(
      "A closure's environment is typed once per variable",
      `Quick,
      () => {
        module F = IdTagged.FreshGrammar;
        let xs = F.Exp.list_lit(List.init(5000, ~f=i => F.Exp.int(i)));
        let uses = (n, x) =>
          List.init(n, ~f=_ => F.Exp.var(Var.of_literal(x)));
        let with_xs =
          Environment.extend(Environment.empty, (Var.of_literal("xs"), xs));
        let inner =
          Exp.fresh(Closure(with_xs, F.Exp.tuple(uses(50, "xs"))));
        let env = Environment.extend(with_xs, (Var.of_literal("g"), inner));
        let closure =
          Exp.fresh(
            Closure(env, F.Exp.tuple(uses(50, "xs") @ uses(50, "g"))),
          );
        let t0 = Stdlib.Sys.time();
        let _ = InternalTyping.mk(ctx, closure);
        let ms = (Stdlib.Sys.time() -. t0) *. 1000.;
        check(
          bool,
          Printf.sprintf("typed in %.0fms", ms),
          true,
          Float.(ms < 1000.),
        );
      },
    ),
  ],
);
