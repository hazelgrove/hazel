/* Tests for the `let f(args) = body` function-definition sugar.

   Covers:
     - Typechecking parity with the desugared `let f = fun (args) -> body` form
     - Parameter-type annotations (`f(x: Int, y) = ...`)
     - Optional return-type annotations (`f(...) : Ret = ...`)
     - Single- and zero-argument forms
     - Recursive bindings through the sugar
     - Every id in the surface term survives into the info map */

open Alcotest;
open Test_Statics_Prelude;
open Language;
open FTemp;
open Typ;

/* Collect every id present in the surface expression by walking all
   sub-term annotations (exp / pat / typ / tpat / ...). */
let collect_ids = (exp: Exp.t): list(Id.t) => {
  let acc = ref([]);
  let collect = (a: IdTagged.IdTag.t) => {
    acc := a.ids @ acc^;
    a;
  };
  let _ = Grammar.map_exp_annotation(collect, exp);
  acc^;
};

/* After rewriting `let f(args) = def` to `let f = fun (args) -> def`,
   every id that appeared in the surface term must still resolve to
   some Info.t in the map produced by statics. */
let info_map_preserves_ids = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(src);
      let m = statics(exp);
      let missing =
        collect_ids(exp)
        |> List.filter(~f=id =>
             !Id.equal(id, Id.invalid)
             && Option.is_none(Statics.Map.lookup(id, m))
           );
      Alcotest.(check(list(string)))(
        src ++ " — every surface id appears in the info map",
        [],
        List.map(~f=Id.show, missing),
      );
    },
  );

/* Locate the sugar's binder pattern in a parsed expression (a top-level
   `let`, or the first item of a top-level module body) and return the ids
   of (a) the optional outer `Asc` wrapper and (b) the inner
   `Ap(Var(f), args)` wrapper. */
let binder_wrapper_ids = (exp: Exp.t): (option(Id.t), Id.t) => {
  let of_binder = (p: Language.Pat.t) =>
    switch (IdTagged.term_of(p)) {
    | Asc(inner, _) => (Some(IdTagged.rep_id(p)), IdTagged.rep_id(inner))
    | _ => (None, IdTagged.rep_id(p))
    };
  switch (IdTagged.term_of(exp)) {
  | Let(p, _, _) => of_binder(p)
  | Module([{term: ModLet(p, _), _}, ..._]) => of_binder(p)
  | _ => Alcotest.fail("expected a top-level Let or module body")
  };
};

/* Check that the info entries at the sugar-introduced pattern wrappers
   carry the arrow type directly (so the cursor inspector renders
   `: <arrow>` instead of `: ? consistent with expected type <arrow>`). */
let binder_info_shape = (name, src, expected_arrow) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(src);
      let m = statics(exp);
      let (asc_id_opt, ap_id) = binder_wrapper_ids(exp);
      let check_at = (~label, id) =>
        switch (Statics.Map.lookup(id, m)) {
        | Some(InfoPat({cls, ty, ana, _})) =>
          Alcotest.(check(string))(
            label ++ " — cls",
            Cls.show(Cls.Pat(ApFunc)),
            Cls.show(cls),
          );
          Alcotest.check(
            testable_typ,
            label ++ " — ty",
            expected_arrow,
            ty,
          );
          Alcotest.check(
            testable_typ,
            label ++ " — ana",
            expected_arrow,
            ana,
          );
        | Some(_) => Alcotest.fail(label ++ ": expected InfoPat")
        | None => Alcotest.fail(label ++ ": no info at binder id")
        };
      check_at(~label="Ap wrapper", ap_id);
      Option.iter(~f=check_at(~label="Asc wrapper"), asc_id_opt);
    },
  );

let tests = (
  "Statics.FunctionSugar",
  [
    /* ===== Typechecking: sugar matches the desugared form ===== */
    fully_consistent_typecheck(
      "let f(x, y) = x + y in f(3, 4)",
      "let f(x: Int, y: Int) = x + y in f(3, 4)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "with return-type annotation",
      "let f(x: Int, y: Int): Int = x + y in f(3, 4)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "single argument",
      "let inc(x: Int): Int = x + 1 in inc(3)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "curried arguments",
      "let add(x: Int)(y: Int): Int = x + y in add(3)(4)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "single argument, no annotations",
      "let inc(x) = x + 1 in inc(3)",
      Some(int()),
    ),
    /* ===== Curried definitions: `let f(x)(y) = …` ===== */
    fully_consistent_typecheck(
      "curried: full type is a chain of arrows",
      "let f(x: Int)(y: Bool): Int = x in f",
      Some(arrow(int(), arrow(bool(), int()))),
    ),
    fully_consistent_typecheck(
      "curried: partial application",
      "let f(x: Int)(y: Int): Int = x + y in f(1)",
      Some(arrow(int(), int())),
    ),
    fully_consistent_typecheck(
      "curried: leading nullary group",
      "let f()(x: Int): Int = x + 1 in f()(2)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "curried: trailing nullary group",
      "let f(x: Int)(): Int = x in f(2)()",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "curried: three argument groups",
      "let f(a: Int)(b: Int)(c: Int): Int = a + b + c in f(1)(2)(3)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "curried: recursive",
      "let sum(n: Int)(acc: Int): Int = if n == 0 then acc else sum(n - 1)(acc + n) in sum(4)(0)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "curried: pattern arguments",
      "let f((a, b))(c) = a + b + c in f((1, 2))(3)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "curried: module member",
      "module M = { let f(x: Int)(y: Int): Int = x + y } in M.f(1)(2)",
      Some(int()),
    ),
    inconsistent_typecheck(
      "curried: wrong type for a later argument group is rejected",
      parse_exp({|let f(x: Int)(y: Bool): Int = x in f(1)(2)|}),
    ),
    inconsistent_typecheck(
      "curried: body using a later group at the wrong type is rejected",
      parse_exp({|let f(x: Int)(y: Bool): Int = y in f(1)(true)|}),
    ),
    inconsistent_typecheck(
      "curried: over-application is rejected",
      parse_exp({|let f(x: Int)(y: Int): Int = x + y in f(1)(2)(3)|}),
    ),
    fully_consistent_typecheck(
      "ordinary let binding does not activate function sugar",
      "let x = 1 in x",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "zero arguments",
      "let answer(): Int = 42 in answer()",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "recursive definition through sugar",
      "let fact(n: Int): Int = if n == 0 then 1 else n * fact(n - 1) in fact(3)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "sugar yields the same arrow type as `fun`",
      "let f(x: Int, y: Int): Int = x + y in f",
      Some(arrow(prod([int(), int()]), int())),
    ),
    fully_consistent_typecheck(
      "nested let inside sugar body",
      "let f(x: Int): Int = let y = x + 1 in y in f(2)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "sugar chained with another let",
      "let inc(x) = x + 1 in let double(x) = x * 2 in double(inc(3))",
      Some(int()),
    ),
    /* ===== Module members: funlet exports the head name =====
       Regression: value_exports used Pat.bound_vars, which descends an
       Ap pattern's argument — the module exported the PARAMETERS
       instead of the function ("Label not found" at m.g, unbound
       parameter vars in the export tuple). */
    fully_consistent_typecheck(
      "module member in funlet form is exported by name",
      "let m = { let g(x: Int): Int = x + 1 } in m.g(2)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "funlet member sees earlier members",
      "let m = { let a = 10; let g(x) = x + a } in m.g(2)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "funlet member shadowing keeps the later binding",
      "let m = { let g(x) = x + 1; let g(x) = x + 2 } in m.g(1)",
      Some(int()),
    ),
    /* ===== Error surfaces: inconsistent return-type annotation =====
       `f(...) : Int = "nope"` must produce at least one static error. */
    inconsistent_typecheck(
      "return type mismatch is rejected",
      parse_exp({|let f(x: Int): Int = "nope" in f(1)|}),
    ),
    /* ===== ID preservation =====
       Ensure every id in the surface term survives into the info map
       so downstream features (cursor, highlighting, explain-this) work. */
    info_map_preserves_ids(
      "ids preserved: simple sugar",
      "let f(x: Int, y: Int) = x + y in f(3, 4)",
    ),
    info_map_preserves_ids(
      "ids preserved: sugar with return type",
      "let f(x: Int, y: Int): Int = x + y in f(3, 4)",
    ),
    info_map_preserves_ids(
      "ids preserved: single arg",
      "let inc(x) = x + 1 in inc(3)",
    ),
    info_map_preserves_ids(
      "ids preserved: zero args",
      "let answer(): Int = 42 in answer()",
    ),
    info_map_preserves_ids(
      "ids preserved: curried (inner f(x) node)",
      "let f(x: Int)(y: Int) = x + y in f(3)(4)",
    ),
    info_map_preserves_ids(
      "ids preserved: curried with return type and nullary group",
      "let f(x: Int)()(z: Int): Int = x + z in f(3)()(4)",
    ),
    info_map_preserves_ids(
      "ids preserved: recursive",
      "let fact(n: Int): Int = if n == 0 then 1 else n * fact(n - 1) in fact(3)",
    ),
    /* ===== Cursor inspector display =====
       The binder `f(args)` (and its outer `Asc` wrapper if present)
       should report the function's arrow type directly, so the
       cursor inspector shows `: <arrow>` rather than
       `: ? consistent with expected type <arrow>`. */
    binder_info_shape(
      "binder info: Ap wrapper carries arrow type",
      "let f(x: Int, y: Int) = x + y in f(3, 4)",
      arrow(prod([int(), int()]), int()),
    ),
    binder_info_shape(
      "binder info: Asc wrapper with return type",
      "let f(x: Int, y: Int): Int = x + y in f(3, 4)",
      arrow(prod([int(), int()]), int()),
    ),
    /* ===== Module bodies =====
       A shorthand item is lowered to a `let` and desugared by the same
       code; a signature's expected type is ascribed to the function name. */
    fully_consistent_typecheck(
      "module member: the sugar yields the arrow type",
      "{ let f(x: Int, y: Int): Int = x + y }.f",
      Some(arrow(prod([int(), int()]), int())),
    ),
    fully_consistent_typecheck(
      "module member: ascribed by its signature",
      "module M : { let f : (Int, Int) -> Int } = { let f(x, y) = x + y } in M.f(3, 4)",
      Some(int()),
    ),
    info_map_preserves_ids(
      "ids preserved: module member",
      "{ let f(x: Int, y: Int) = x + y }.f(3, 4)",
    ),
    info_map_preserves_ids(
      "ids preserved: module member with return type, under a signature",
      "module M : { let f : (Int, Int) -> Int } = { let f(x, y): Int = x + y } in M.f(3, 4)",
    ),
    binder_info_shape(
      "binder info: module member",
      "{ let f(x: Int, y: Int): Int = x + y }",
      arrow(prod([int(), int()]), int()),
    ),
    fully_consistent_typecheck(
      "curried module member keeps its function type when a param shadows it",
      {|module M = { let g(x: Int)(g: Bool): Int = x } in M.g(1)(true)|},
      Some(int()),
    ),
  ],
);
