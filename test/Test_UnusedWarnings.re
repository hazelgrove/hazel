open Alcotest;
open Language;
open Test_Statics_Prelude;

/* Extract the set of variable names that have UnusedVar warnings */
let unused_warnings = (s: Statics.Map.t): list(string) =>
  Id.Map.fold(s, ~init=[], ~f=(~key as _id, ~data as info: Info.t, acc) =>
    switch (Info.warnings_of(info)) {
    | [Pat(UnusedVar(name))] => [name, ...acc]
    | _ => acc
    }
  )
  |> List.sort(~compare=String.compare);

let check_unused = (name, input, expected_unused) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(input);
      let s = statics(exp);
      let actual = unused_warnings(s);
      let expected = List.sort(~compare=String.compare, expected_unused);
      check(list(string), name, expected, actual);
    },
  );

/* The theorem pattern `t`'s own Info, from statics of `input`. */
let theorem_binder = (input, name): Info.pat => {
  let found =
    Id.Map.fold(
      statics(parse_exp(input)),
      ~init=None,
      ~f=(~key as _id, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoPat({ user_term: { term: Var(n), _ }, _ } as p)
          when String.equal(n, name) =>
        Some(p)
      | _ => acc
      }
    );
  switch (found) {
  | Some(p) => p
  | None => fail("no pattern info for " ++ name)
  };
};

/* --- A module that is mentioned anywhere is used --- */

/* A random program binds modules one after another, each of a few names, so that
   they shadow each other, and mentions them in every place that a type or an
   expression can stand. The model is which binding each mention is of; the
   others are the unused ones. No expression is a hole, beside which nothing is
   called unused. */
module Mentions = {
  module Gen = QCheck.Gen;
  open Gen;

  /* A fresh key for each binding, also on each use of it. In a
     piece the keys follow the names in source order. The first
     occurrence of a key is the binder. */
  type scope = list((string, Id.t));
  type piece = (string, list(Id.t));

  /* Only `m` can also be bound by a `let`. */
  let names = ["A", "B", "m"];

  /* Pieces put together. */
  let around = (pieces: list(piece), text: list(string) => string): piece => (
    text(List.map(pieces, ~f=fst)),
    List.concat_map(pieces, ~f=snd),
  );

  let mention = (scope: scope, ~member): t(piece) => {
    let bound =
      List.filter(names, ~f=List.Assoc.mem(scope, ~equal=String.equal));
    switch (bound) {
    | [] => return((String.equal(member, "T") ? "Int" : "1", []))
    | [_, ..._] =>
      oneof_list(bound)
      >|= (
        name => (
          name ++ "." ++ member,
          [List.Assoc.find_exn(scope, name, ~equal=String.equal)],
        )
      )
    };
  };

  /* Every form of a type, around types and expressions that mention. A module `B`
     that a signature declares hides the one outside for the items after it. */
  let rec typ = (depth, scope: scope): t(piece) =>
    if (depth == 0) {
      oneof_weighted([
        (4, mention(scope, ~member="T")),
        (1, oneof_list([("Int", []), ("?", [])])),
      ]);
    } else {
      let part = typ(depth - 1, scope);
      let one = form =>
        part >|= (ty => around([ty], tys => form(List.hd_exn(tys))));
      let two = form =>
        map2(
          (a, b) =>
            around([a, b], tys =>
              form(List.nth_exn(tys, 0), List.nth_exn(tys, 1))
            ),
          part,
          part,
        );
      oneof([
        part,
        one(Printf.sprintf("[%s]")),
        one(Printf.sprintf("(a=%s)")),
        one(Printf.sprintf("(poly a -> a -> %s)")),
        one(Printf.sprintf("(rec a -> (a, %s))")),
        one(Printf.sprintf("Option(%s)")),
        one(Printf.sprintf("{ type U = %s; let y : U }")),
        two(Printf.sprintf("(%s, %s)")),
        two(Printf.sprintf("(%s -> %s)")),
        two(Printf.sprintf("(+L(%s) +R(%s))")),
        two(Printf.sprintf("Result(%s, %s)")),
        /* two types where one is wanted: a hole that holds both */
        two(Printf.sprintf("(%s %s)")),
        map2(
          ((a, used_a), (b, used_b)) => {
            let declared = Id.mk();
            (
              Printf.sprintf(
                "{ let z : %s; module B : { type T = %s }; let y : B.T }",
                a,
                b,
              ),
              used_a @ [declared, ...used_b] @ [declared],
            );
          },
          part,
          part,
        ),
        exp(depth - 1, scope)
        >|= (
          ((e, used)) => (
            Printf.sprintf("proof_of (%s) == 1 end", e),
            used,
          )
        ),
      ]);
    }
  /* Every form of an expression with a type or a pattern in it. */
  and exp = (depth, scope: scope): t(piece) =>
    if (depth == 0) {
      mention(scope, ~member="x");
    } else {
      let ty = typ(depth - 1, scope);
      let of_type = form => ty >|= (((ty, used)) => (form(ty), used));
      oneof([
        mention(scope, ~member="x"),
        map2(
          (a, b) =>
            around([a, b], es => "(" ++ String.concat(~sep=", ", es) ++ ")"),
          exp(depth - 1, scope),
          exp(depth - 1, scope),
        ),
        of_type(Printf.sprintf("(undefined : %s)")),
        of_type(Printf.sprintf("(fun (y : %s) -> y)")),
        of_type(Printf.sprintf("(fun ((y : %s), z) -> (y, z))")),
        of_type(Printf.sprintf("(fix (y : %s) -> y)")),
        of_type(Printf.sprintf("(forall (y : %s) -> y == y)")),
        of_type(Printf.sprintf("(typfun a -> fun (y : a) -> y)@<%s>")),
        of_type(Printf.sprintf("(type U = %s in 1)")),
        of_type(Printf.sprintf("(type U(a) = (a, %s) in 1)")),
        of_type(Printf.sprintf("(type U = +K(%s) in 1)")),
        of_type(Printf.sprintf("(let (y : %s) = undefined in y)")),
        of_type(Printf.sprintf("(let f(y : %s) = y in f)")),
        of_type(Printf.sprintf("(let (y, [z : %s]) = undefined in (y, z))")),
        of_type(
          Printf.sprintf(
            "(case undefined | (y : %s)::_ => y | _ => undefined end)",
          ),
        ),
        of_type(Printf.sprintf("(use %s in 1)")),
        of_type(Printf.sprintf("{ type U = %s; let y = 1 }.y")),
        of_type(Printf.sprintf("{ let y : %s = undefined }.y")),
        of_type(
          Printf.sprintf(
            "(module P : { let y : %s } = { let y = undefined } in P.y)",
          ),
        ),
      ]);
    };

  /* One binding, with the modules that it mentions itself. */
  let binding = (scope, name): t(piece) => {
    let* keyword =
      String.equal(name, "m")
        ? oneof_list(["let", "module"]) : return("module");
    let bind = (~at="", ty, x) =>
      Printf.sprintf(
        "%s %s%s = { type T = %s; let x = %s } in ",
        keyword,
        name,
        at,
        ty,
        x,
      );
    oneof([
      typ(1, scope) >|= (((ty, used)) => (bind(ty, "1"), used)),
      exp(1, scope) >|= (((e, used)) => (bind("Int", e), used)),
      typ(1, scope)
      >|= (
        ((ty, used)) => (
          bind(
            ~at=Printf.sprintf(" : { type T = Int; let x : %s }", ty),
            "Int",
            "undefined",
          ),
          used,
        )
      ),
    ]);
  };

  type program = {
    text: string,
    keys: list(Id.t),
  };

  let program: t(program) = {
    let rec go = (n, scope: scope, text, keys) =>
      if (n == 4) {
        let+ (body, used) = exp(3, scope);
        {
          text: text ++ body,
          keys: keys @ used,
        };
      } else {
        let* name = oneof_list(names);
        let* (def, used) = binding(scope, name);
        let key = Id.mk();
        go(
          n + 1,
          [(name, key), ...scope],
          text ++ def,
          keys @ [key, ...used],
        );
      };
    go(0, [], "", []);
  };

  /* Pair the generator's keys with the written names before checking.
     This distinguishes even two uses of different bindings named B. */
  let expected = (keys, seg) => {
    open Haz3lcore;
    let tiles =
      EditingPrelude.find_tiles(
        t => List.exists(names, ~f=name => Tile.has_label(t, [name])),
        seg,
      );
    let rec collect = (bindings, rest) =>
      switch (rest) {
      | [] => bindings
      | [(key, binder: Tile.t), ...rest] =>
        let (uses, others) =
          List.partition_tf(rest, ~f=((k, _)) => Id.equal(k, key));
        let references =
          List.fold(
            uses,
            ~init=Id.Set.singleton(binder.id),
            ~f=(ids, (_, t: Tile.t)) =>
            Id.Set.add(ids, t.id)
          );
        let name = List.hd_exn(Tile.label(binder));
        collect(
          Id.Map.set(bindings, ~key=binder.id, ~data=(name, references)),
          others,
        );
      };
    collect(Id.Map.empty, List.zip_exn(keys, tiles));
  };

  /* The same of a program that statics has read: what names each module's
     binding, for the cursor. */
  let found = (m: Statics.Map.t) =>
    Id.Map.fold(
      m, ~init=Id.Map.empty, ~f=(~key as id, ~data as info: Info.t, found) =>
      switch (info) {
      | InfoPat({ user_term: { term: Var(name), _ }, _ })
      | InfoMPat({ user_term: { term: Var(name), _ }, _ })
          when
            Id.equal(id, Info.id_of(info))
            && List.mem(names, name, ~equal=String.equal) =>
        let references = Statics.Map.ids_referencing_binding(m, id);
        Id.Map.set(found, ~key=id, ~data=(name, references));
      /* Only a module has one of these names. */
      | _ => found
      }
    );

  /* Every highlighted name belongs to this particular binder. */
  let references_agree = (expected, m) =>
    Id.Map.equal(
      ((name, a), (other, b)) =>
        String.equal(name, other) && Id.Set.equal(a, b),
      expected,
      found(m),
    )
    || QCheck.Test.fail_reportf("module references differ by binding site");

  /* A binder with no other occurrence is the one that gets the warning. */
  let warnings_agree = (expected, m) => {
    let wanted =
      Id.Map.filter_mapi(
        expected,
        ~f=(~key, ~data) => {
          let (name, ids) = data;
          Id.Set.equal(ids, Id.Set.singleton(key)) ? Some([name]) : None;
        },
      );
    let actual =
      Id.Map.filter_map(m, ~f=info =>
        switch (
          List.filter_map(Info.warnings_of(info), ~f=warning =>
            switch ((warning: Warning.list_item)) {
            | Pat(UnusedVar(name))
                when List.mem(names, name, ~equal=String.equal) =>
              Some(name)
            | _ => None
            }
          )
        ) {
        | [] => None
        | warnings => Some(warnings)
        }
      );
    Id.Map.equal(List.equal(String.equal), wanted, actual)
    || QCheck.Test.fail_reportf(
         "unused module warnings differ by binding site",
       );
  };

  let agrees = ({ text, keys }) => {
    let seg = CorpusUtil.seg_of(text);
    let wanted = expected(keys, seg);
    let m = statics_unchecked(Haz3lcore.MakeTerm.go(seg).term);
    references_agree(wanted, m) && warnings_agree(wanted, m);
  };

  /* Four definitions and three names force shadowing even in one
     draw. The full run covers the different positions of uses. */
  let law =
    QuickAndSlow.law(
      ~quick=1,
      ~count=500,
      "each module use names its own binder and only unused binders get warnings",
      QCheck.make(~print=p => p.text, program),
      agrees,
    );
};

/* Even two demands of the same type have different annotations, so an
   exchange of their types is observable. */
let demand = n => {
  let expected_ty =
    switch (n / 5) {
    | 0 => Typ.fresh(Atom(Int))
    | 1 => Typ.fresh(Atom(Bool))
    | _ => Typ.fresh(Unknown(Internal))
    };
  (
    Int.to_string(n mod 5),
    {
      CoCtx.id: Id.mk(),
      expected_ty,
    },
  );
};

/* Leaving the binding of 0 removes its uses. A path root for 1 binds
   no value. Each surviving use keeps its demand and its order. */
let leaves_in_order = codes => {
  let groups = List.map(codes, ~f=List.map(~f=demand));
  let typ = Typ.temp(Atom(Int));
  let (inner, _) = Typ.bind_var(Ctx.empty, ~name="0", ~id=Id.mk(), ~typ, ());
  let (inner, _) = Typ.bind_path_root(inner, ~name="1", ~id=Id.mk(), ~typ);
  let actual =
    List.map(groups, ~f=xs =>
      List.map(xs, ~f=((x, u: CoCtx.entry)) =>
        CoCtx.singleton(x, u.id, u.expected_ty)
      )
      |> CoCtx.union
    )
    |> CoCtx.union
    |> CoCtx.mk(Ctx.empty, inner)
    |> CoCtx.to_list
    |> List.concat_map(~f=((x, us)) => List.map(us, ~f=u => (x, u)));
  let expected =
    List.concat(groups)
    |> List.filter(~f=((x, _)) => !String.equal(x, "0"))
    |> List.stable_sort(~compare=((x, _), (y, _)) => String.compare(x, y));
  Poly.equal(expected, actual);
};

let ordered_uses =
  QuickAndSlow.law(
    ~quick=8,
    ~count=500,
    "leaving a binding keeps all other uses and their demands in order",
    QCheck.(
      list_size(
        Gen.int_bound(8),
        list_size(Gen.int_bound(10), int_bound(14)),
      )
    ),
    leaves_in_order,
  );

let tests = (
  "Unused Variable Warnings",
  [
    check_unused(
      "a type in a nested module declaration uses its module",
      "module A = { type T = Int } in { type U = { module B : { type T = A.T } }; let y = 1 }.y",
      [],
    ),
    check_unused(
      "theorem: declaration needs no reference",
      "theorem t = true in 0",
      [],
    ),
    check_unused(
      "theorem: referenced declaration",
      "theorem t = true in t",
      [],
    ),
    check_unused(
      "theorem: shadowed declarations",
      "theorem t = true in theorem t = true in 0",
      [],
    ),
    check_unused(
      "theorem: invalid pattern bindings are exempt too",
      "theorem (x, y) = true in 0",
      [],
    ),
    check_unused(
      "theorem: ordinary bindings still warn",
      "let x = 1 in theorem t = true in fun y -> 0",
      ["x", "y"],
    ),
    check_unused(
      "theorem: exemption does not use an outer binding",
      "let t = 1 in theorem t = true in 0",
      ["t"],
    ),
    check_unused(
      "theorem: statement uses outer binding",
      "let x = 1 in theorem t = x == x in 0",
      [],
    ),
    check_unused(
      "theorem: statement uses outer binding (invalid pattern)",
      "let x = 1 in theorem (a, b) = x == x in 0",
      [],
    ),
    test_case(
      "theorem: exemption does not record its name as a use",
      `Quick,
      () => {
        let t = theorem_binder("theorem t = true in 0", "t");
        check(
          bool,
          "t is not in its own co_ctx",
          false,
          CoCtx.has_any(t.co_ctx, ["t"]),
        );
      },
    ),
    test_case(
      "theorem: binder's info has the proof type",
      `Quick,
      () => {
        let t = theorem_binder("theorem t = true in t", "t");
        check(
          bool,
          "t : ProofOf(...)",
          true,
          switch (Typ.term_of(t.ty)) {
          | ProofOf(_) => true
          | _ => false
          },
        );
      },
    ),
    check_unused("forall: used binder", "forall (x : Int) -> x == x", []),
    check_unused("forall: unused binder", "forall (x : Int) -> true", ["x"]),
    check_unused(
      "forall: tuple partial use",
      "forall (x : Int, y : Int) -> x == x",
      ["y"],
    ),
    check_unused(
      "forall: nested binders both used",
      "forall (x : Int) -> forall (y : Int) -> x == y",
      [],
    ),
    check_unused(
      "forall: nested unused inner binder",
      "forall (x : Int) -> forall (y : Int) -> x == x",
      ["y"],
    ),
    check_unused(
      "forall: shadowed outer binder unused",
      "forall (x : Int) -> forall (x : Int) -> x == x",
      ["x"],
    ),
    check_unused(
      "forall: both shadowed binders unused",
      "forall (x : Int) -> forall (x : Int) -> true",
      ["x", "x"],
    ),
    check_unused(
      "forall: let shadows binder",
      "forall (x : Int) -> let x = 1 in x == x",
      ["x"],
    ),
    check_unused(
      "forall: bound use does not escape",
      "let x = 1 in forall (x : Int) -> x == x",
      ["x"],
    ),
    check_unused(
      "forall: free use reaches outer binding",
      "let x = 1 in forall (y : Int) -> x == y",
      [],
    ),
    check_unused(
      "forall: hole suppresses warning",
      "forall (x : Int) -> ?",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET BINDINGS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused("let: used variable", "let x = 1 in x + 1", []),
    check_unused("let: unused variable", "let x = 1 in 2", ["x"]),
    check_unused(
      "let: underscore-prefixed suppresses warning",
      "let _x = 1 in 2",
      [],
    ),
    check_unused(
      "let: multiple bindings, one unused",
      "let x = 1 in let y = 2 in x",
      ["y"],
    ),
    check_unused(
      "let: multiple bindings, both unused",
      "let x = 1 in let y = 2 in 3",
      ["x", "y"],
    ),
    check_unused(
      "let: tuple destructuring, partial use",
      "let (x, y) = (1, 2) in x",
      ["y"],
    ),
    check_unused(
      "let: tuple destructuring, both used",
      "let (x, y) = (1, 2) in x + y",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET: HOLES SUPPRESS WARNINGS
       If the body contains a hole, we don't know
       what it will eventually become — it might use
       the variable. So suppress the warning.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "let: hole in body suppresses warning",
      "let x = 1 in 0 + ?",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET: UNDERSCORE PREFIX IN PATTERNS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "let: underscore-prefixed pattern suppresses warning",
      "let _x = 1 in 2",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       LET: RECURSION
       A let of a function is recursive: the definition's
       uses of the let's own name are to itself, not to an
       outer binding of that name.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "let rec: shadowed outer binding is unused",
      "let go = 1 in let go = fun i -> if i == 0 then 0 else go(i - 1) in go(3)",
      ["go"],
    ),
    check_unused(
      "let rec: shadowed outer binding is unused (function sugar)",
      "let f = 5 in let f(n) = if n == 0 then 0 else f(n - 1) in f(2)",
      ["f"],
    ),
    check_unused(
      "let rec: outer binding read by a recursive function is used",
      "let go = 1 in let f = fun i -> if i == 0 then go else f(i - 1) in f(3)",
      [],
    ),
    check_unused(
      "let: non-recursive shadowing reads the outer binding",
      "let x = 1 in let x = x + 1 in x",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       FUNCTIONS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused("fun: used parameter", "fun x -> x + 1", []),
    check_unused("fun: unused parameter", "fun x -> 1", ["x"]),
    check_unused(
      "fun: underscore-prefixed parameter suppresses warning",
      "fun _x -> 1",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: BASIC CO-CONTEXT BEHAVIOR
       Each branch's pattern should be checked against
       only its own branch body's co-context.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: all branches use their variable",
      "let s = 1 in case s | x => x + 1 | y => y + 2 end",
      [],
    ),
    check_unused(
      "case: one branch unused",
      "let s = 1 in case s | x => x + 1 | y => 0 end",
      ["y"],
    ),
    check_unused(
      "case: all branches unused",
      "let s = 1 in case s | x => 0 | y => 1 end",
      ["x", "y"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: CO-CONTEXT INDEPENDENCE BETWEEN BRANCHES
       A variable used in branch 1 should NOT suppress
       the warning for the same-named variable in branch 2.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: same var name, used in first branch only",
      "let s = 1 in case s | x => x | x => 0 end",
      ["x"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: OUTER CO-CONTEXT PROPAGATION
       Pattern-bound variables should NOT leak into
       the outer co-context. An outer let binding that
       is only referenced inside a match branch body
       via a same-named pattern var should still be
       considered unused at the outer level.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: outer variable shadowed by pattern, outer is unused",
      "let x = 1 in let s = 2 in case s | x => x end",
      ["x"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       CASE: CONSTRUCTOR PATTERNS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "case: constructor pattern, payload used",
      "type T = A(Int) + B(Int) in let s : T = A(1) in case s | A(x) => x | B(y) => y end",
      [],
    ),
    check_unused(
      "case: constructor pattern, payload unused",
      "type T = A(Int) + B(Int) in let s : T = A(1) in case s | A(x) => 0 | B(y) => 1 end",
      ["x", "y"],
    ),
    check_unused(
      "case: constructor pattern, one payload unused",
      "type T = A(Int) + B(Int) in let s : T = A(1) in case s | A(x) => x | B(y) => 0 end",
      ["y"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       MODULE: EXPRESSION DOT ACCESS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "module: used via expression dot access",
      "module M = { let x = 1 } in M.x",
      [],
    ),
    check_unused(
      "module: let binding used via expression dot access",
      "let m = { let x = 1 } in m.x",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       MODULE: QUALIFIED TYPE ACCESS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "module: used via qualified type in pattern annotation",
      "module M = { type T = Int } in let x : M.T = 5 in x",
      [],
    ),
    check_unused(
      "module: a signature's own module member is not a use",
      "module P = { type T = Int } in let m : { module P : { type T = Bool }; let x : P.T } = { module P = { type T = Bool }; let x = true } in m",
      ["P"],
    ),
    check_unused(
      "module: a path before a same-named module member means the outer module",
      "module P = { type T = Int } in let m : { let x : P.T; module P : { type T = Bool } } = { let x = 1; module P = { type T = Bool } } in m",
      [],
    ),
    check_unused(
      "module: used via qualified type inside a signature literal",
      "module M = { type T = Int } in let s : { let y : M.T } = { let y = 1 } in s",
      [],
    ),
    check_unused(
      "module: used via qualified type inside a signature alias",
      "module M = { type T = Int } in type S = { let y : M.T } in let s : S = { let y = 1 } in s",
      [],
    ),
    check_unused(
      "module: used via qualified type in a module signature's type member",
      "module M = { type T = Int } in module N : { type U = M.T } = { type U = Int } in N",
      [],
    ),
    check_unused(
      "module: used via qualified type in expression ascription",
      "module M = { type T = Int } in (5 : M.T) + 0",
      [],
    ),
    check_unused(
      "module: used via qualified type in type alias",
      "module M = { type T = Int } in type D = M.T in 5",
      [],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       MODULE: UNUSED
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "module: unused module",
      "module M = { let x = 1 } in 5",
      ["M"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       SIGNATURES: NO WARNINGS
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "sig: variables in signatures never have unused warnings",
      "let m : { let x : Int } = { let x = 1 } in m.x",
      [],
    ),
    check_unused(
      "sig: signature vars not flagged even when module is unused",
      "let m : { let x : Int } = { let x = 1 } in 5",
      ["m"],
    ),
    /* ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
       TUPLE EXTENSION: CO-CONTEXT PROPAGATION
       The ... operator should propagate co-contexts
       from both operands.
       ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ */
    check_unused(
      "tuple extension: variable used in base of spread",
      "let x = (a=1, b=2) in x ... (a=3)",
      [],
    ),
    check_unused(
      "tuple extension: variable used in extension of spread",
      "let x = 1 in (a=1, b=2) ... (a=x)",
      [],
    ),
    check_unused(
      "tuple extension: fun param used in spread",
      "fun e -> e ... (a=1)",
      [],
    ),
    check_unused(
      "tuple extension: unused variable not in spread",
      "let x = 1 in (a=1, b=2) ... (a=3)",
      ["x"],
    ),
    check_unused(
      "tuple extension: one used one unused",
      "let x = (a=1, b=2) in let y = 1 in x ... (a=3)",
      ["y"],
    ),
    check_unused(
      "tuple extension: both operands use different variables",
      "let x = (a=1, b=2) in let y = 3 in x ... (a=y)",
      [],
    ),
    check_unused(
      "malformed label: variable used left of = in a tuple",
      "let x = 1 in (x + 1 = 2, 3)",
      [],
    ),
    check_unused(
      "malformed label: variable used left of = in a singleton",
      "let x = 1 in (x + 1 = 2)",
      [],
    ),
    check_unused(
      "malformed label: variable used as a projected label",
      "let x = 1 in (a=1).(x + 1)",
      [],
    ),
    check_unused(
      "malformed label: variable used left of = in a deferred argument",
      "let x = 1 in let f = fun (a=y, b=z) -> y + z in f(x + 1 = 2, _)",
      [],
    ),
    check_unused(
      "select_labels: variable in label position",
      {|let k = 1 in select_labels((x=2), k)|},
      [],
    ),
    check_unused(
      "group_by_label: variable in pivot position",
      {|let k = 1 in group_by_label([(x="a")], k)|},
      [],
    ),
    check_unused(
      "partial select_labels: variable in label position",
      {|let k = 1 in select_labels(_, k)|},
      [],
    ),
    check_unused(
      "select_labels: hole in label position",
      {|let y = 1 in select_labels((x=2), ?)|},
      [],
    ),
  ]
  @ Mentions.law
  @ ordered_uses,
);
