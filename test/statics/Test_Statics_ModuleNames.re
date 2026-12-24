open Alcotest;
open Language;
open Test_Statics_Prelude;

/* Which module a name stands for (ModuleNames), as its context entry notes. */

/* A module path as written: `P.Inner`. */
let rec show_path = (path: Typ.t): string =>
  switch (path.term) {
  | Var(x) => TyVar.written(x)
  | ProdProjection(left, { term: Label(label), _ }) =>
    show_path(left) ++ "." ++ label
  /* A note is a path without parentheses. */
  | _ => Alcotest.fail("Not a path: " ++ Typ.show(path))
  };

/* The context at the program's one `here`. */
let ctx_at_here = (map: Statics.Map.t): Ctx.t =>
  info_where(
    map,
    fun
    | Atom(String("here")) => true
    | _ => false,
  ).
    ctx;

let module_a = "module A = { type T = Int; let start = 1; module Inner = { type U = Int } } in ";

/* After `binding`, each name stands for the module given, or for none. */
let notes_test = (name, binding, expected: list((string, option(string)))) =>
  test_case(
    name,
    `Quick,
    () => {
      let source = module_a ++ binding ++ " \"here\"";
      let ctx = ctx_at_here(statics(parse_exp(source)));
      List.iter(expected, ~f=((x, module_)) =>
        switch (Ctx.lookup_var(ctx, x)) {
        | Some({ stands_for, _ }) =>
          Alcotest.(check(option(string)))(
            x ++ " in " ++ source,
            module_,
            Option.map(stands_for, ~f=show_path),
          )
        | None => Alcotest.fail(x ++ " is not bound in " ++ source)
        }
      );
    },
  );

let a = Some("A");
let inner = Some("A.Inner");

let note_tests = [
  notes_test("module", "module B = A in", [("B", a), ("A", None)]),
  notes_test("let", "let b = A in", [("b", a)]),
  notes_test("A member", "let i = A.Inner in", [("i", inner)]),
  notes_test("Parentheses", "module B = ((A)) in", [("B", a)]),
  notes_test(
    "A name for a name",
    "module B = A in module C = B in",
    [("C", a)],
  ),
  notes_test(
    "A member of a name",
    "module B = A in module I = B.Inner in",
    [("I", inner)],
  ),
  notes_test(
    "The module meant, not the one of the same name",
    "module B = A in module A = { type T = Bool } in module C = A in",
    [("B", a), ("A", None), ("C", a)],
  ),
  notes_test(
    "A block that ends in a name",
    "module B = (let x = 1 in type Y = Int in test true end; let c = A in c) in",
    [("B", a)],
  ),
  notes_test(
    "A block whose own module it ends in",
    "module B = (module C = { type T = Int } in C) in",
    [("B", None)],
  ),
  notes_test(
    "The parts of a tuple",
    "let (b, (i, n)) = (A, (A.Inner, 1)) in",
    [("b", a), ("i", inner), ("n", None)],
  ),
  notes_test(
    "The labeled parts of a tuple",
    "let (y=b, x=i) = (x=A.Inner, y=A) in",
    [("b", a), ("i", inner)],
  ),
  notes_test(
    "Two names for a module gone out of scope",
    "let (b, c) = (module C = { type T = Int } in (C, C)) in",
    [("b", None), ("c", Some("b"))],
  ),
  notes_test(
    "A member of a module gone out of scope",
    "let (b, c) = (module C = { module I = { type T = Int } } in (C, C.I)) in",
    [("b", None), ("c", Some("b.I"))],
  ),
  notes_test(
    "Members of a module gone out of scope, before it",
    "let (d, c, b) = (module C = { module I = { module J = { type T = Int } } } in (C.I.J, C.I, C)) in",
    [("b", None), ("c", Some("b.I")), ("d", Some("b.I.J"))],
  ),
  notes_test(
    "Not through an annotation",
    "let b : { type T = Int } = A in let c = (A : { type T = Int }) in",
    [("b", None), ("c", None)],
  ),
  notes_test(
    "Not through what computes a module",
    "let f = fun m -> m in let b = f(A) in let c = (if true then A else A) in let [d] = [A] in let e = (case 1 | _ => A end) in",
    [("b", None), ("c", None), ("d", None), ("e", None)],
  ),
  notes_test(
    "Not for a value that is no module",
    "let x = 1 in let y = x in let n = A.start in",
    [("y", None), ("n", None)],
  ),
  notes_test(
    "Duplicate pattern variable does not carry earlier binding's stands_for",
    "let (x, x) = (A, { type T = String; let x : T = \"hi\" }) in",
    [("x", None)],
  ),
  test_case(
    "Duplicate pattern variable does not make leave_scope unsound",
    `Quick,
    () => {
      let source = {|
        module A = { type T = Int; let x : T = 1 } in
        let y = (
          let (x, x) = (A, { type T = String; let x : T = "hi" }) in
          let v : x.T = "hi" in
          v
        ) in
        y + 1
      |};
      let map = statics(parse_exp(source));
      let y_info =
        info_where(
          map,
          fun
          | Var("y") => true
          | _ => false,
        );
      check(
        bool,
        "y has type String, not A.T",
        true,
        Typ.equal(y_info.syn_ty, Atom(String) |> Typ.temp),
      );
      check(
        bool,
        "y + 1 is marked inconsistent",
        true,
        !List.is_empty(y_info.marks),
      );
    },
  ),
  test_case(
    "Signature-annotated module item is a module of its own",
    `Quick,
    () => {
      let source = {|
        module A = { type T = Int; let x : T = 1 } in
        module M : { module B : { type T = String; let x : T }; let y : Int } = {
          module B = A;
          let y = (let w = (module C = B in let v : C.T = "hi" in v) in w + 1)
        } in
        M.y
      |};
      let map = statics(parse_exp(source));
      let w_info =
        info_where(
          map,
          fun
          | Var("w") => true
          | _ => false,
        );
      check(
        bool,
        "w + 1 is marked inconsistent rather than adopting A.T",
        true,
        !List.is_empty(w_info.marks),
      );
    },
  ),
  notes_test(
    "Partially labeled tuple pattern keeps inferred label and closed non-module",
    "let (y=m, n) = (A, { type T = String; let x : T = \"hi\" }) in",
    [("m", a), ("n", None)],
  ),
  notes_test(
    "Partially labeled tuple pattern with hole keeps inferred label",
    "let (y=m, n) = (A, ?) in",
    [("m", a), ("n", None)],
  ),
  test_case(
    "Partially labeled tuple destructuring does not assign A to the second element",
    `Quick,
    () => {
      let source = {|
        module A = { type T = Int; let x : T = 1 } in
        let w = (
          let (y=m, n) = (A, { type T = String; let x : T = "hi" }) in
          let v : n.T = "hi" in
          v
        ) in
        w + 1
      |};
      let map = statics(parse_exp(source));
      let w_info =
        info_where(
          map,
          fun
          | Var("w") => true
          | _ => false,
        );
      check(
        bool,
        "w has type String, not A.T",
        true,
        Typ.equal(w_info.syn_ty, Atom(String) |> Typ.temp),
      );
      check(
        bool,
        "w + 1 is marked inconsistent",
        true,
        !List.is_empty(w_info.marks),
      );
    },
  ),
  test_case(
    "Case with partially labeled tuple pattern does not assign A to the second element",
    `Quick,
    () => {
      let source = {|
        module A = { type T = Int; let x : T = 1 } in
        let w = (
          case (A, { type T = String; let x : T = "hi" })
          | (y=m, n) => let v : n.T = "hi" in v
          end
        ) in
        w + 1
      |};
      let map = statics(parse_exp(source));
      let w_info =
        info_where(
          map,
          fun
          | Var("w") => true
          | _ => false,
        );
      check(
        bool,
        "w + 1 is marked inconsistent",
        true,
        !List.is_empty(w_info.marks),
      );
    },
  ),
];

let canonical_tests = [
  test_case(
    "Paths of two names for a module are one path",
    `Quick,
    () => {
      let source = module_a ++ "module B = A in \"here\"";
      let ctx = ctx_at_here(statics(parse_exp(source)));
      let path = (x, labels) =>
        switch (Ctx.lookup_var(ctx, x)) {
        | Some({ name, _ }) =>
          Typ.canonical_path(
            ctx,
            Typ.project(Var(name) |> Typ.temp, labels),
          )
        | None => Alcotest.fail(x ++ " is not bound")
        };
      check(
        bool,
        "A.Inner",
        true,
        Typ.equal(path("A", ["Inner"]), path("B", ["Inner"])),
      );
      check(
        bool,
        "A and A.Inner",
        false,
        Typ.equal(path("A", []), path("B", ["Inner"])),
      );
    },
  ),
];

let tests = ("Statics.ModuleNames", note_tests @ canonical_tests);
