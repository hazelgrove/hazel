// Type-atom source tests
open Alcotest;
open Language;
open Test_Statics_Slicing_Prelude;

let entry_of = (e: Exp.t, name: string): (Id.t, Typ.t) => {
  let (m, _) = Statics.mk(CoreSettings.on, base_ctx(), e);
  let use = exp_var(e, name);
  switch (Statics.Map.lookup_exp(use, m)) {
  | Some({ctx, _}) =>
    switch (Ctx.lookup_var(ctx, name)) {
    | Some({id, typ, _}) => (id, typ)
    | None => Alcotest.fail("no entry for " ++ name)
    }
  | None => Alcotest.fail("no info for use of " ++ name)
  };
};

let rec atom = (path: list(int), t: Typ.t): Id.t =>
  switch (Typ.term_of(t), path) {
  | (Parens(inner), _) => atom(path, inner)
  | (_, []) => Typ.rep_id(t)
  | (_, [i, ...rest]) =>
    switch (List.nth_opt(Typ.children(t), i)) {
    | Some(child) => atom(rest, child)
    | None => Alcotest.fail("bad atom path")
    }
  };

let source_case =
    (
      name: string,
      program: string,
      var: string,
      path: list(int),
      expected: option((string, string)),
    ) =>
  test_case(
    name,
    `Quick,
    () => {
      let e = parse_exp(program);
      let (focus, ty) = entry_of(e, var);
      let ty = Exp.replace_all_ids_typ(ty);
      let target = atom(path, ty);
      let found =
        Statics.slice_source(~ctx=base_ctx(), ~focus, e, ty, target)
        |> Option.map(((id, direction)) =>
             (
               switch (find_any(id, e)) {
               | Some(a) => render_any(a)
               | None => "<missing>"
               },
               switch (direction) {
               | `Syn => "syn"
               | `Ana => "ana"
               },
             )
           );
      check(option(pair(string, string)), "source", expected, found);
    },
  );

let cases = [
  source_case(
    "tuple-ctor",
    "let x = (1, 2) in x",
    "x",
    [],
    Some(("(1, 2)", "syn")),
  ),
  source_case(
    "operator-int",
    "let x = 1 + 2 in x",
    "x",
    [],
    Some(("1 + 2", "syn")),
  ),
  source_case(
    "annotation-int",
    "let x : Int = 3 in x",
    "x",
    [],
    Some(("Int", "ana")),
  ),
  source_case(
    "relay-through-var",
    "let y = true in let x = y in x",
    "x",
    [],
    Some(("true", "syn")),
  ),
  source_case(
    "arrow-domain-annotation",
    "let f = fun (y : Int) -> y in f",
    "f",
    [0],
    Some(("Int", "syn")),
  ),
  source_case(
    "arrow-ctor",
    "let f = fun (y : Int) -> y in f",
    "f",
    [],
    Some(("fun (y:(Int)) -> y", "syn")),
  ),
  source_case(
    "tuple-component",
    "let x = (1, 2 + 3) in x",
    "x",
    [1],
    Some(("2 + 3", "syn")),
  ),
  source_case(
    "annotation-flows-into-fun",
    "let f : Int -> Int = fun y -> y in f",
    "y",
    [],
    Some(("Int", "ana")),
  ),
  source_case(
    "ascription-synthesises",
    "let x = (3 : Int) in x",
    "x",
    [],
    Some(("Int", "syn")),
  ),
];

let tests = ("Statics.Slicing.Sources", cases);
