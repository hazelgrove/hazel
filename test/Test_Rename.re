/* Rename (#1292): renaming the binder at the caret, or the one the
   reference at the caret resolves to, together with every reference. */
open Alcotest;
open Haz3lcore;

/* Perform Rename(None,name) on init (¦ marks the caret); the printed result
   (with caret) or the failure. */
let rename = (init: string, name: string): result(string, Action.Failure.t) =>
  Test_Editing.perform_one(
    Rename(None, name),
    Test_Editing.parse_with_caret(init),
  )
  |> Result.map(~f=Test_Editing.printer);

let result =
  result(
    string,
    testable(Fmt.of_to_string(Action.Failure.show), Action.Failure.equal),
  );

let renames = (~name, init, new_name, expected) =>
  test_case(name, `Quick, () =>
    check(result, name, Ok(expected), rename(init, new_name))
  );

let choose_name = "Choose a name defined in this editor.";
let unknown_carrier = {|Not renaming "x" to "z": a label on a value of unknown type may refer to this member.|};
let member_collision = {|Not renaming "x" to "y": the module has another member "y".|};
let changed_label = (old, by) =>
  Printf.sprintf(
    {|Not renaming "%s" to "%s": a parameter would match a different label.|},
    old,
    by,
  );

let refuses = (~name, ~reason, init, new_name) =>
  test_case(name, `Quick, () =>
    switch (rename(init, new_name)) {
    | Ok(printed) => fail("Expected a refusal, got " ++ printed)
    | Error(CantRename(actual)) => check(string, name, reason, actual)
    | Error(e) => fail("Expected CantRename, got " ++ Action.Failure.show(e))
    }
  );

/* Refused because new_name is not a name of the old one's kind there */
let invalid_name = (~name, init, new_name) =>
  test_case(name, `Quick, () =>
    check(
      result,
      name,
      Error(CantRename("\"" ++ new_name ++ "\" is not a valid name here.")),
      rename(init, new_name),
    )
  );

/* Both ends of a selection must still be valid caret positions after
   shortening the name, whichever end was the anchor. */
let selection_ends = () => {
  let check_end = (label, z) =>
    Option.iter(Test_SelectionEdits.caret_fault(z), ~f=why =>
      failf("%s: %s", label, why)
    );
  let selected = (input, name, expected) => {
    let z = Test_Editing.parse_zipper(input);
    check(string, "partial selection", input, Test_Editing.printer(z));
    switch (Test_Editing.perform_one(Rename(None, name), z)) {
    | Ok(after) =>
      check_end("focus", after);
      check_end("anchor", Zipper.toggle_focus(after));
      check(string, input, expected, Test_Editing.printer(after));
    | Error(e) => fail(Action.Failure.show(e))
    };
  };
  selected("fun a§b¦ -> 0", "x", "fun §x¦ -> 0");
  selected("fun a¦b§ -> 0", "x", "fun ¦x§ -> 0");
  selected("fun a§b¦c -> abc", "xy", "fun x§y¦ -> xy");
  selected("fun abc -> a¦b§c", "xy", "fun xy -> x¦y§");
};

/* Construct uses before and after the second binder. Local binders,
   labels and member names stay literal while we vary the two names. */
let scoped_text = (~inner, ~at_use, ~outer_read, ~unfinished, contexts, x, y) => {
  let mark = (here, name) => here ? "¦" ++ name : name;
  let context =
    fun
    | 0 => "(let x = 0 in x)"
    | 1 => "(fun x -> x)(" ++ y ++ ")"
    | 2 => "(case " ++ y ++ " | x => x end)"
    | 3 => "(module M = { let x = " ++ y ++ " } in M.x)"
    | 4 => "(x=" ++ y ++ ", y=0).x"
    | _ => "(let y = 0 in y)";

  Printf.sprintf(
    "let %s = 1 in let k = %s in let %s = 2 in %s%s",
    mark(!inner && !at_use, x),
    mark(!inner && at_use, x),
    mark(inner && !at_use, y),
    unfinished ? "(" : "",
    String.concat(
      ~sep=" + ",
      [mark(inner && at_use, y)]
      @ (outer_read ? [x] : [])
      @ List.map(contexts, ~f=context),
    ),
  );
};

/* F2 changes just the chosen occurrences. Giving both bindings the
   same name is safe exactly when the later body never reads the first. */
let scoped_rename = {
  let allowed = QuickAndSlow.aim(~minimum=1, "required renames");
  let missing = QuickAndSlow.aim(~minimum=1, "missing closers");
  let blocked = QuickAndSlow.aim(~minimum=1, "required capture refusals");
  QuickAndSlow.law(
    ~quick=1,
    ~count=160,
    ~aims=[allowed, blocked, missing],
    "only a use across the second binder prevents shadowing",
    QCheck.(
      pair(int_bound(31), list_size(Gen.int_range(0, 4), int_bound(5)))
    ),
    ((bits, contexts)) => {
      let inner = bits land 1 == 0;
      let outer_read = bits land 2 != 0;
      let at_use = bits land 4 != 0;
      let fresh = bits land 8 != 0;
      let unfinished = bits land 16 != 0;
      let code =
        scoped_text(~inner, ~at_use, ~outer_read, ~unfinished, contexts);
      let src = code("x", "y");
      let by = fresh ? "z" : inner ? "x" : "y";
      let expected =
        if (outer_read && !fresh) {
          QuickAndSlow.reach(blocked);
          Error(
            Action.Failure.CantRename(
              inner
                ? {|Not renaming "y" to "x": a use of "x" would refer to this definition instead.|}
                : {|Not renaming "x" to "y": a use would refer to another "y".|},
            ),
          );
        } else {
          QuickAndSlow.reach(allowed);
          Ok(inner ? code("x", by) : code(by, "y"));
        };
      let z = Test_Editing.parse_with_caret(src);
      check(string, "source", src, Test_Editing.printer(z));
      if (unfinished) {
        check(
          bool,
          "missing closer",
          false,
          List.is_empty(Segment.incomplete_tiles_incr(Zipper.zip(z))),
        );
        QuickAndSlow.reach(missing);
      };
      check(
        result,
        src,
        expected,
        Test_Editing.perform_one(Rename(None, by), z)
        |> Result.map(~f=Test_Editing.printer),
      );
      true;
    },
  );
};

let tests = (
  "Rename",
  [
    renames(
      ~name="from a reference",
      "let x = 1 in x + ¦x",
      "count",
      "let count = 1 in count + ¦count",
    ),
    renames(
      ~name="from the binder",
      "let ¦x = 1 in x + x",
      "y",
      "let ¦y = 1 in y + y",
    ),
    renames(
      ~name="function parameter",
      "fun ¦x -> x + 1",
      "n",
      "fun ¦n -> n + 1",
    ),
    renames(
      ~name="binder inside a tuple pattern",
      "let (a, ¦b) = (1, 2) in a + b",
      "c",
      "let (a, ¦c) = (1, 2) in a + c",
    ),
    renames(
      ~name="only the indicated binding, not a shadowed one",
      "let ¦x = 1 in let y = x in let x = 2 in x + y",
      "z",
      "let ¦z = 1 in let y = z in let x = 2 in x + y",
    ),
    renames(
      ~name="the inner of two shadowing bindings",
      "let x = 1 in let x = x + 1 in ¦x",
      "x2",
      "let x = 1 in let x2 = x + 1 in ¦x2",
    ),
    renames(
      ~name="shadowing a name the scope does not use",
      "let y = 1 in let ¦x = 2 in x",
      "y",
      "let y = 1 in let ¦y = 2 in y",
    ),
    renames(
      ~name="constructor",
      "type T = ¦A + B in A",
      "C",
      "type T = ¦C + B in C",
    ),
    renames(
      ~name="caret inside a token is kept within the new name",
      "let abc = 1 in ab¦c",
      "xy",
      "let xy = 1 in x¦y",
    ),
    renames(
      ~name="caret inside a token falls back to before it",
      "let abc = 1 in a¦bc",
      "z",
      "let z = 1 in ¦z",
    ),
    renames(
      ~name="same name is a no-op",
      "let x = 1 in ¦x",
      "x",
      "let x = 1 in ¦x",
    ),
    renames(
      ~name="recursive function",
      "let ¦f = fun n -> if n == 0 then 0 else f(n - 1) in f(3)",
      "g",
      "let ¦g = fun n -> if n == 0 then 0 else g(n - 1) in g(3)",
    ),
    renames(
      ~name="constructor from a case pattern",
      "type T = A(Int) + B in case A(1) | ¦A(n) => n | B => 0 end",
      "C",
      "type T = C(Int) + B in case C(1) | ¦C(n) => n | B => 0 end",
    ),
    renames(
      ~name="type alias from an annotation",
      "type T = Int in let x : ¦T = 1 in x",
      "U",
      "type U = Int in let x : ¦U = 1 in x",
    ),
    renames(
      ~name="typfun type variable",
      "typfun ¦a -> fun (x : a) -> x",
      "b",
      "typfun ¦b -> fun (x : b) -> x",
    ),
    renames(
      ~name="poly type variable from the binder",
      "let f : poly ¦a -> a -> a = typfun a -> fun x -> x in f",
      "b",
      "let f : poly ¦b -> b -> b = typfun a -> fun x -> x in f",
    ),
    renames(
      ~name="poly type variable from a reference",
      "let f : poly a -> ¦a -> a = typfun a -> fun x -> x in f",
      "b",
      "let f : poly b -> ¦b -> b = typfun a -> fun x -> x in f",
    ),
    renames(
      ~name="variable bound by a forall proposition",
      "forall ¦n -> n == n",
      "m",
      "forall ¦m -> m == m",
    ),
    /* Errors already in the program don't block a rename: only new
       ones do. */
    renames(
      ~name="with an existing type error",
      "let ¦x = 1 in x + true",
      "y",
      "let ¦y = 1 in y + true",
    ),
    renames(
      ~name="with an existing free variable",
      "let ¦x = 1 in x + zz",
      "y",
      "let ¦y = 1 in y + zz",
    ),
    renames(
      ~name="with an existing bad application",
      "let ¦x = 1 in x(2)",
      "y",
      "let ¦y = 1 in y(2)",
    ),
    /* The parse/print round trip of a multihole moves the caret to after
       the token and prints the hole as ~, rename or not. */
    renames(
      ~name="with an existing multihole",
      "let x = 1 in ¦x + 1 2",
      "y",
      "let y = 1 in y¦ + 1 ~2",
    ),
    refuses(
      ~name="free variable",
      ~reason=choose_name,
      "let x = 1 in ¦y",
      "z",
    ),
    invalid_name(~name="not a name", "let x = 1 in ¦x + 2", "1"),
    invalid_name(~name="keyword", "let x = 1 in ¦x", "let"),
    invalid_name(~name="delimiter", "let x = 1 in ¦x", "then"),
    invalid_name(~name="two tokens", "let x = 1 in ¦x", "a b"),
    invalid_name(~name="empty", "let x = 1 in ¦x", ""),
    invalid_name(~name="variable to constructor", "let x = 1 in ¦x", "X"),
    invalid_name(
      ~name="variable to a bool literal",
      "let x = 1 in ¦x",
      "true",
    ),
    invalid_name(
      ~name="type alias to a base type from a reference",
      "type T = Int in let x : ¦T = 1 in x",
      "Int",
    ),
    invalid_name(
      ~name="unused binder to a bool literal",
      "let ¦x = 1 in 2",
      "true",
    ),
    invalid_name(
      ~name="unused binder to a constructor",
      "let ¦x = 1 in 2",
      "X",
    ),
    invalid_name(~name="unused binder to a wildcard", "let ¦x = 1 in 2", "_"),
    invalid_name(
      ~name="unused parameter to an int literal",
      "fun ¦x -> 2",
      "3",
    ),
    test_case("type alias to a base type", `Quick, () =>
      check(
        result,
        "explanation",
        Error(CantRename("Renaming this definition would cause an error.")),
        rename("type ¦T = Int in 1", "Int"),
      )
    ),
    invalid_name(
      ~name="constructor to a variable",
      "type T = ¦A + B in A",
      "a",
    ),
    refuses(
      ~name="new name captures an inner reference",
      ~reason={|Not renaming "x" to "y": a use would refer to another "y".|},
      "let ¦x = 1 in let y = 2 in x + y",
      "y",
    ),
    refuses(
      ~name="new name captures an outer reference",
      ~reason=
        {|Not renaming "y" to "x": a use of "x" would refer to this definition instead.|},
      "let x = 1 in let ¦y = 2 in x + y",
      "x",
    ),
    test_case(
      "a declaration in a module editor",
      `Quick,
      () => {
        let z =
          Option.value_exn(
            Parser.to_zipper(~root=Mod, "let x = 1; let y = x"),
          );
        let map =
          CompositionGo.Public.mk_statics_with(
            ~root=Mod,
            Language.CoreSettings.on,
            z,
          );
        let site =
          Util.Id.Map.to_alist(map)
          |> List.find_map(~f=((id, i)) =>
               switch (i) {
               | Language.Info.InfoPat({
                   user_term: { term: Var("x"), _ },
                   _,
                 }) =>
                 Some(id)
               | InfoPat(_)
               | InfoExp(_)
               | InfoTyp(_)
               | InfoTPat(_)
               | InfoMPat(_)
               | InfoMod(_)
               | InfoSig(_)
               | InfoLabel(_)
               | InfoDrv(_)
               | Secondary(_) => None
               }
             )
          |> Option.value_exn;
        switch (Rename.go(~root=Mod, ~id=site, "n", z)) {
        | Ok(z) =>
          check(
            string,
            "member",
            "let n = 1; let y = n",
            Printer.of_zipper(~holes="?", z),
          )
        | Error(e) => fail(e)
        };
      },
    ),
    renames(
      ~name="module value path",
      "module M = { let ¦x = 1 } in M.x",
      "y",
      "module M = { let ¦y = 1 } in M.y",
    ),
    renames(
      ~name="module type in use",
      "module M = { type ¦T = Int } in use M.T in 1",
      "U",
      "module M = { type ¦U = Int } in use M.U in 1",
    ),
    renames(
      ~name="signature, member and path",
      "module M : { let ¦x : Int } = { let x = 1 } in M.x",
      "y",
      "module M : { let ¦y : Int } = { let y = 1 } in M.y",
    ),
    renames(
      ~name="a type shared through two paths",
      "module M : { type T = ?; let x : T } = { type T = Int; let x = 1 } in module N = M in let y : N.¦T = M.x in y",
      "U",
      "module M : { type U = ?; let x : U } = { type U = Int; let x = 1 } in module N = M in let y : N.¦U = M.x in y",
    ),
    renames(
      ~name="only the second name of a module",
      "module M = { type T = Int; let x = 1 } in module ¦N = M in let y : N.T = M.x in N.x",
      "P",
      "module M = { type T = Int; let x = 1 } in module ¦P = M in let y : P.T = M.x in P.x",
    ),
    renames(
      ~name="an unlisted member used by the implementation",
      "module M : { let x : Int } = { let ¦z = 1; let x = z } in M.x",
      "a",
      "module M : { let x : Int } = { let ¦a = 1; let x = a } in M.x",
    ),
    test_case(
      "a projected name after a member gap in signature and body", `Quick, () =>
      Array.iter(
        Test_RoundtripFuzz.member_boundaries,
        ~f=gap => {
          let program = name =>
            Printf.sprintf(
              "module M : {let x : Int%slet %s : Int} = {let x = 1%slet %s = x} in M.¦%s",
              gap,
              name,
              gap,
              name,
              name,
            );
          let expected =
            Test_Editing.printer(
              Test_Editing.parse_with_caret(program("z")),
            );
          check(
            result,
            program("y"),
            Ok(expected),
            rename(program("y"), "z"),
          );
        },
      )
    ),
    renames(
      ~name="through nested module alias",
      "module M = { module N = { let x = 1 } } in module A = M in A.N.¦x",
      "y",
      "module M = { module N = { let y = 1 } } in module A = M in A.N.¦y",
    ),
    renames(
      ~name="quoted use",
      "let ¦$x = 1 in of_alfa_exp $x end",
      "$y",
      "let ¦$y = 1 in of_alfa_exp $y end",
    ),
    renames(
      ~name="alias parameter",
      "type Pair(¦a) = (a, a) in 1",
      "b",
      "type Pair(¦b) = (b, b) in 1",
    ),
    renames(
      ~name="a type and module sharing a name",
      "module Q = { module T = { type U = Int }; type ¦T = Bool } in let x : Q.T = true in let y : Q.T.U = 1 in y",
      "B",
      "module Q = { module T = { type U = Int }; type ¦B = Bool } in let x : Q.B = true in let y : Q.T.U = 1 in y",
    ),
    renames(
      ~name="a projected type with a parameter",
      "module M = { type L(a) = (a, a) } in let x : M.¦L(Int) = (1, 2) in x",
      "Pair",
      "module M = { type Pair(a) = (a, a) } in let x : M.¦Pair(Int) = (1, 2) in x",
    ),
    renames(
      ~name="a signature shared by two bodies",
      "type S = { let x : Int } in module M : S = { let ¦x = 1 } in module N : S = { let x = 2 } in M.x + N.x",
      "n",
      "type S = { let n : Int } in module M : S = { let ¦n = 1 } in module N : S = { let n = 2 } in M.n + N.n",
    ),
    refuses(
      ~name="structural label",
      ~reason=choose_name,
      "let p = (x=1, y=2) in p.¦x",
      "n",
    ),
    refuses(
      ~name="unknown carrier",
      ~reason=unknown_carrier,
      "module M = { let ¦x = 1 } in let m : ? = M in m.x",
      "z",
    ),
    refuses(
      ~name="unknown argument",
      ~reason=unknown_carrier,
      "module M = { let ¦x = 1 } in let f = fun m -> m.x in f(M)",
      "z",
    ),
    renames(
      ~name="a different projection outside the known read",
      "module M = { let ¦x = 1 } in let p = (x=1, y=2) in let q : ? = p in (let a = p.x in q).y",
      "z",
      "module M = { let ¦z = 1 } in let p = (x=1, y=2) in let q : ? = p in (let a = p.x in q).y",
    ),
    renames(
      ~name="known unrelated carrier",
      "module M = { let ¦x = 1 } in let p = (x=1, y=2) in p.x",
      "z",
      "module M = { let ¦z = 1 } in let p = (x=1, y=2) in p.x",
    ),
    test_case(
      "a duplicate binding is an error, not a bad spelling", `Quick, () =>
      check(
        result,
        "explanation",
        Error(CantRename("Renaming this definition would cause an error.")),
        rename("let (x, ¦y) = (1, 2) in 3", "x"),
      )
    ),
    refuses(~name="prelude", ~reason=choose_name, "¦string_length", "len"),
    refuses(
      ~name="module member collision",
      ~reason=member_collision,
      "module M = { let ¦x = 1; let y = 2 } in M.x",
      "y",
    ),
    refuses(
      ~name="module member collision, from the signature",
      ~reason=member_collision,
      "module M : { let ¦x : Int } = { let y = 2; let x = 1 } in M.x",
      "y",
    ),
    refuses(
      ~name="module member collision, from a path",
      ~reason=member_collision,
      "module M : { let x : Int } = { let y = 2; let x = 1 } in M.¦x",
      "y",
    ),
    test_case(
      "folds keep their syntax",
      `Quick,
      () => {
        let folded =
          Test_Editing.perform(
            Test_Editing.parse_zipper("let x = 1 in §x + 1¦"),
            [Test_Editing.fold, Move(Start)] @ Test_Editing.mv_r(4),
          );
        let forward =
          Test_Editing.perform_one(Rename(None, "y"), folded)
          |> Result.ok
          |> Option.value_exn;
        check(
          result,
          "folded use",
          Ok(Test_Editing.printer(folded)),
          Test_Editing.perform_one(Rename(None, "x"), forward)
          |> Result.map(~f=Test_Editing.printer),
        );
      },
    ),
    test_case(
      "shortening a selected name preserves valid endpoints",
      `Quick,
      selection_ends,
    ),
    renames(
      ~name="the signature still hides the earlier member",
      "module M : { let x : Int } = { let ¦x = 1; let x = 2 } in M.x",
      "z",
      "module M : { let x : Int } = { let ¦z = 1; let x = 2 } in M.x",
    ),
    renames(
      ~name="a local use of a hidden member under a named signature",
      "type S = { let x : Int } in module M : S = { let x = 1; let y = ¦x; let x = 2 } in M.x",
      "z",
      "type S = { let x : Int } in module M : S = { let z = 1; let y = ¦z; let x = 2 } in M.x",
    ),
    refuses(
      ~name="a shadowed member would become an export",
      ~reason={|Not renaming "x" to "z": the module would gain a member "z".|},
      "module M = { let ¦x = 1; let x = 2 } in M",
      "z",
    ),
    refuses(
      ~name="renaming the last x exposes its predecessor",
      ~reason={|Not renaming "x" to "z": the module has another member "x".|},
      "module M = { let x = 1; let x = 2 } in M.¦x",
      "z",
    ),
    refuses(
      ~name="a private rename cannot capture a use",
      ~reason=
        {|Not renaming "x" to "z": a use of "z" would refer to this definition instead.|},
      "let z = 0 in module M : { let x : Int } = { let ¦x = 1; let x = z } in M.x",
      "z",
    ),
    renames(
      ~name="the signature still hides the earlier type",
      "module M : { type T = Int } = { type ¦T = Bool; type T = Int } in M",
      "U",
      "module M : { type T = Int } = { type ¦U = Bool; type T = Int } in M",
    ),
    renames(
      ~name="the signature still hides the earlier module",
      "module M : { module N : {} } = { module ¦N = {}; module N = {} } in M.N",
      "P",
      "module M : { module N : {} } = { module ¦P = {}; module N = {} } in M.N",
    ),
    renames(
      ~name="rename the private member back before the last declaration",
      "module M : { let x : Int } = { let ¦z = 1; let x = 2 } in M.x",
      "x",
      "module M : { let x : Int } = { let ¦x = 1; let x = 2 } in M.x",
    ),
    refuses(
      ~name="a hole in the signature can expose the extra member",
      ~reason={|Not renaming "x" to "z": the module would gain a member "z".|},
      "module M : { let x : Int; ? } = { let ¦x = 1; let x = 2 } in M",
      "z",
    ),
    refuses(
      ~name="a private rename must not replace the public x",
      ~reason={|Not renaming "z" to "x": the module has another member "x".|},
      "module M : { let x : Int } = { let x = 1; let ¦z = 2 } in M.x",
      "x",
    ),
    renames(
      ~name="a lifted module shadows the constructor in a pattern binding",
      "type T = +N in module ¦N = {} in let (y=z) = N in z",
      "M",
      "type T = +N in module ¦M = {} in let (y=z) = M in z",
    ),
    renames(
      ~name="a module use under a singleton annotation names its module",
      "type T = +N in module N = {} in (¦N : (a=Int))",
      "M",
      "type T = +N in module M = {} in (¦M : (a=Int))",
    ),
    renames(
      ~name="nested singletons preserve a capitalized variable",
      "type T = +N in module ¦N = {} in let (a=(a=q)) = N in q",
      "M",
      "type T = +N in module ¦M = {} in let (a=(a=q)) = M in q",
    ),
    renames(
      ~name=
        "two inferred labels still select the older constructor required by T",
      "type T = +¦N in type S = +N in (N : (a=(b=T)))",
      "M",
      "type T = +¦M in type S = +N in (M : (a=(b=T)))",
    ),
    renames(
      ~name="a newer constructor does not own the inherited type T",
      "type T = +N in type S = +¦N in (N : (a=(b=T)))",
      "M",
      "type T = +N in type S = +¦M in (N : (a=(b=T)))",
    ),
    renames(
      ~name="a constructor pattern under an inferred label",
      "module N = {} in type T = +¦N in case (? : (a=T)) | N => 1 end",
      "M",
      "module N = {} in type T = +¦M in case (? : (a=T)) | M => 1 end",
    ),
    renames(
      ~name="an inferred label preserves the binding of a pattern use",
      "module N = {} in type T = +N in case (? : (a=T)) | ¦N => 1 end",
      "M",
      "module N = {} in type T = +M in case (? : (a=T)) | ¦M => 1 end",
    ),
    renames(
      ~name="nested pattern labels choose the older constructor required by T",
      "type T = +N in type S = +N in case (? : (a=(b=T))) | ¦N => 1 end",
      "M",
      "type T = +M in type S = +N in case (? : (a=(b=T))) | ¦M => 1 end",
    ),
    renames(
      ~name="the pattern and its scrutinee share the same constructor",
      "type T = +¦N in case (a=N) | N => 1 end",
      "M",
      "type T = +¦M in case (a=M) | M => 1 end",
    ),
    renames(
      ~name="the pattern points to the same constructor as its scrutinee",
      "type T = +N in case (a=N) | ¦N => 1 end",
      "M",
      "type T = +M in case (a=M) | ¦M => 1 end",
    ),
    refuses(
      ~name="lifted parameter from the binder",
      ~reason=changed_label("x", "y"),
      "let f : (x=Int) -> Int = fun ¦x -> x in f(1)",
      "y",
    ),
    refuses(
      ~name="lifted parameter from a use",
      ~reason=changed_label("x", "y"),
      "let f : (x=Int) -> Int = fun x -> ¦x in f(1)",
      "y",
    ),
    refuses(
      ~name="nested lifted parameter from the binder",
      ~reason=changed_label("x", "y"),
      "let f : (x=(x=Int)) -> Int = fun ¦x -> x in f(1)",
      "y",
    ),
    refuses(
      ~name="nested lifted parameter from a use",
      ~reason=changed_label("x", "y"),
      "let f : (x=(x=Int)) -> Int = fun x -> ¦x in f(1)",
      "y",
    ),
    renames(
      ~name="lifted parameter to the same name from the binder",
      "let f : (x=Int) -> Int = fun ¦x -> x in f(1)",
      "x",
      "let f : (x=Int) -> Int = fun ¦x -> x in f(1)",
    ),
    renames(
      ~name="lifted parameter to the same name from a use",
      "let f : (x=Int) -> Int = fun x -> ¦x in f(1)",
      "x",
      "let f : (x=Int) -> Int = fun x -> ¦x in f(1)",
    ),
    refuses(
      ~name="parameter gaining an inferred label",
      ~reason=changed_label("y", "x"),
      "let f : (x=Int) -> Int = fun ¦y -> y in f(1)",
      "x",
    ),
    renames(
      ~name="parameter keeping no inferred label",
      "let f : (x=Int) -> Int = fun ¦y -> y in f(1)",
      "z",
      "let f : (x=Int) -> Int = fun ¦z -> z in f(1)",
    ),
    renames(
      ~name="parameter with an explicit label",
      "let f : (x=Int) -> Int = fun (x=¦x) -> x in f(1)",
      "y",
      "let f : (x=Int) -> Int = fun (x=¦y) -> y in f(1)",
    ),
    test_case("lifted parameter highlights both binder and use", `Quick, () =>
      List.iter(
        [
          "let f : (x=Int) -> Int = fun x -> x in f(1)",
          "let f : (x=(x=Int)) -> Int = fun x -> x in f(1)",
        ],
        ~f=src => {
          let z = Test_Editing.parse_text(src);
          let map =
            CompositionGo.Public.mk_statics_with(
              ~root=Exp,
              Language.CoreSettings.on,
              z,
            );
          let tiles =
            EditingPrelude.find_tiles(
              t => Tile.has_label(t, ["x"]),
              Zipper.zip(z),
            );
          switch (List.rev(tiles)) {
          | [use, binder, ..._] =>
            let binder_info = Util.Id.Map.find_exn(map, binder.id);
            let use_info = Util.Id.Map.find_exn(map, use.id);
            check(
              list(string),
              src ++ " from binder",
              [Util.Id.to_string(use.id)],
              Language.Statics.Map.var_highlight_ids(map, binder_info)
              |> List.map(~f=Util.Id.to_string),
            );
            check(
              list(string),
              src ++ " from use",
              [Util.Id.to_string(binder.id)],
              Language.Statics.Map.var_highlight_ids(map, use_info)
              |> List.map(~f=Util.Id.to_string),
            );
            check(
              list(string),
              src ++ " bound_in",
              [Util.Id.to_string(binder.id)],
              Language.Statics.Map.bound_in(map, binder.id)
              |> List.map(~f=(b: Language.Binding.t) =>
                   Util.Id.to_string(b.id)
                 ),
            );
          | _ => fail("expected label, binder and use of x in " ++ src)
          };
        },
      )
    ),
  ]
  @ scoped_rename,
);
