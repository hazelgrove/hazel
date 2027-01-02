/* What a name was lives on in the types that speak of it after its scope has ended
   (Typ.leave_scope). None of that leads back to itself. */
open Language;
module Laws = Test_ModuleNameLaws;
module Gen = QCheck.Gen;

let fmt = Printf.sprintf;

/* A program and its elaboration, which has the names that statics gave. */
let check_twice = source => {
  let checked = Laws.check(source);
  ignore(
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), checked.elab),
  );
  checked;
};

/* What is wrong, each on one line. Of two names that are written alike one is shown with
   a tag, as `f~3a1`, which is made of an id. */
let errors = source => {
  let without_tags = error =>
    String.split(error, ~on='~')
    |> List.mapi(~f=(i, part) =>
         i == 0 ? part : String.lstrip(part, ~drop=Char.is_alphanum)
       )
    |> String.concat;
  List.map(check_twice(source).errors, ~f=error =>
    Test_ModuleDesign.on_one_line(error) |> without_tags
  )
  |> List.sort(~compare=String.compare);
};
let has_errors = (name, source, expected) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(list(string), source, expected, errors(source)))
  );

let with_f = "type S = {type T; let v : T} in\nlet f : ? -> S = fun u -> {type T = Int; let v = 1} in\n";
let escapes = (~name, ~term, path) =>
  fmt(
    "Error in term: %s Nature of error: Type %s is hidden and %s goes out of scope here. Return it in a module together with %s",
    term,
    path,
    name,
    name,
  );
let cases = [
  Alcotest.test_case(
    "a returned tuple names the argument of a call in the same module",
    `Quick,
    () => {
      let source = {|type A = { let n : Int } in
type S = { type T; let v : T } in
let f : (a=A, b=A) -> S =
  fun _ -> { type T = Int; let v = 0 } in
let it = fun (p : (a=A, b=A)) ->
  { let pair = p; let value = f(p).v } in it|};
      let (ctx, ty) = Laws.at_it(Laws.clean(source));
      Laws.reads(
        source,
        ctx,
        ty,
        "(a=A,b=A) -> {let pair:(a=A,b=A); let value:f(pair).T}",
      );
    },
  ),
  Alcotest.test_case(
    "a call in a module with a member of a module there",
    `Quick,
    () => {
      let source = "module T = {let f = fun x -> x + 1; module Q = {module R = {let q = 1 + 1}; let r = f(R.q)}} in T.Q.r";
      ignore(check_twice(source): Laws.checked);
      Alcotest.(check(string, source, "3", Laws.value(Laws.clean(source))));
    },
  ),
  has_errors(
    "the same with names that are bound nowhere, and one name at each depth",
    "module T = {let p : ? = A; module Q = {module Q = {let p : Int = free}; let p : Int = p(Q.p)}} in 1",
    [
      "Error in term: A Nature of error: Constructor is not defined",
      "Error in term: free Nature of error: Variable free is not bound",
    ],
  ),
  has_errors(
    "a function whose parameter has a type of a call with the function",
    with_f ++ "let a = fun (x : f(a).T) -> () in ()",
    [escapes(~name="a", ~term="fun (x:f(a).T) -> ()", "f(a).T")],
  ),
  has_errors(
    "two functions, each with the other",
    with_f
    ++ "let (a, b) = (fun (x : f(b).T) -> (), fun (y : f(a).T) -> ()) in ()",
    [
      escapes(
        ~name="b",
        ~term="(fun (x:f(b).T) -> (), fun (y:f(a).T) -> ())",
        "f(b).T",
      ),
    ],
  ),
  has_errors(
    "a call of an unknown function with the function around it",
    "let f : ? = 1 in let a = fun (x : f(a).T) -> () in a",
    [],
  ),
];

/* ==================== Random modules in modules ==================== */

/* Few names, so that one is often bound at several depths. A path that is in scope can
   be another's by now, or have ended: then it is an error, or something else. */
let gen_name = Gen.oneof_list(["p", "q", "f"]);
let gen_module_name = Gen.oneof_list(["Q", "R"]);
let gen_path = paths =>
  Gen.(
    oneof_weighted([
      (8, oneof_list(paths)),
      (1, oneof_list(["free", "A", "Q.p", "R.q"])),
    ])
  );
let gen_type = paths =>
  Gen.(
    oneof([
      oneof_list(["Int", "?"]),
      map2(fmt("%s(%s).T"), gen_path(paths), gen_path(paths)),
    ])
  );
let gen_value = paths => {
  open Gen;
  let path = gen_path(paths);
  oneof_weighted([
    (1, return("1 + 1")),
    (2, path),
    (4, map2(fmt("%s(%s)"), path, path)),
    (
      2,
      map2(
        fmt("fun (x : %s) -> %s"),
        gen_type(paths),
        gen_path(["x", ...paths]),
      ),
    ),
  ]);
};
/* The definitions of a module, and the paths of its values. [paths]: those around it. */
let rec gen_items = (~depth, paths): Gen.t((list(string), list(string))) => {
  open Gen;
  let value = paths => {
    let* name = gen_name;
    let* typ =
      oneof_weighted([
        (3, return("")),
        (1, map(fmt(" : %s"), gen_type(paths))),
      ]);
    /* A function can call itself. */
    let+ value = gen_value([name, ...paths]);
    (fmt("let %s%s = %s", name, typ, value), [name]);
  };
  let inner = paths => {
    let* name = gen_module_name;
    let+ (items, own) = gen_items(~depth=depth - 1, paths);
    (
      fmt("module %s = { %s }", name, String.concat(~sep="; ", items)),
      List.map(own, ~f=path => name ++ "." ++ path),
    );
  };
  let rec go = (n, own) =>
    if (n == 0) {
      return(([], own));
    } else {
      let paths = own @ paths;
      let* (item, bound) =
        depth == 0
          ? value(paths)
          : oneof_weighted([(3, value(paths)), (2, inner(paths))]);
      let+ (items, own) = go(n - 1, bound @ own);
      ([item, ...items], own);
    };
  let* n = int_range(1, 3);
  go(n, []);
};

let module_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=2000,
    ~parts=8,
    "A module has the errors that its items have as definitions",
    QCheck.make(
      ~print=String.concat(~sep=";\n"),
      Gen.map(fst, gen_items(~depth=2, ["f", "g"])),
    ),
    items => {
      let around = with_f ++ "let g = fun x -> x in\n";
      let one =
        fmt(
          "%smodule T = { %s } in 1",
          around,
          String.concat(~sep="; ", items),
        );
      let each =
        around
        ++ String.concat(List.map(items, ~f=item => item ++ " in "))
        ++ "1";
      let (of_one, of_each) = (errors(one), errors(each));
      List.equal(String.equal, of_one, of_each)
      || Laws.fail(
           one,
           fmt(
             "has the errors\n%s\nand its items\n%s",
             String.concat(~sep="\n", of_one),
             String.concat(~sep="\n", of_each),
           ),
         );
    },
  );

module Holes = Test_ModuleHoles;

/* Each function takes a client of the local module's hidden type. */
let scoped_function = {
  open Gen;
  let* m = gen_module_name;
  let* f = gen_name;
  let* result = oneof_list(["Int", "Bool"]);
  let+ body = oneof_list(["1", "true"]);
  let fn = fmt("fun (%s : %s.T -> %s) -> %s(%s.x)", f, m, result, f, m);
  let e = Holes.hides(m, fn);
  let x = fmt("fun v -> %s", body);
  (
    Holes.s0 ++ fmt("%s(%s)", e, x),
    Holes.s0 ++ fmt("let g = %s in g(%s)", e, x),
  );
};

/* Naming a function that leaves a module's scope preserves all errors at a call. */
let naming_preserves_errors = ((direct, named)) =>
  Alcotest.(check(list(string)))(named, errors(named), errors(direct));

let function_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=40,
    "naming a function from a module's scope preserves call errors",
    QCheck.make(~print=fst, scoped_function),
    draw => {
      naming_preserves_errors(draw);
      true;
    },
  );

let binder_cases = {
  let dependent = term =>
    fmt(
      "Error in term: %s Nature of error: Type m.T is hidden and m goes out of scope here. Share the type through a type parameter, as in poly a -> { type T = a; let x : a } -> a",
      term,
    );
  [
    has_errors(
      "call a function from a local module's scope",
      Holes.s0
      ++ Holes.hides("X", "fun (f : X.T -> Int) -> f(X.x)")
      ++ "(fun v -> 1)",
      [],
    ),
    has_errors(
      "a parameter's hidden type in the result",
      Holes.s0 ++ "fun (m : S) -> m.x",
      [dependent("m.x")],
    ),
    has_errors(
      "a parameter's hidden type in another parameter",
      Holes.s0 ++ "fun ((m : S), (v : m.T)) -> m.read(v)",
      [dependent("m.T")],
    ),
    has_errors(
      "a let pattern's hidden type cannot supply the definition's type",
      Holes.s0 ++ Holes.m0 ++ "let (m:S,v:m.T) = (M,M.x) in m.read(v)",
      [
        "Error in term: m.T Nature of error: Expecting type M.T but got inconsistent type m.T",
      ],
    ),
    has_errors(
      "a fixpoint pattern's hidden type in another entry",
      Holes.s0 ++ "fix (m:S,v:m.T) -> (m,v)",
      [dependent("m.T")],
    ),
  ];
};

let tests = (
  "Statics: names that have ended",
  cases @ module_law @ function_law @ binder_cases,
);
