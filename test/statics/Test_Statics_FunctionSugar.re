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
  | Module([{ term: ModLet(p, _), _ }, ..._]) => of_binder(p)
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
        | Some(InfoPat({ cls, ty, ana, _ })) =>
          Alcotest.(check(string))(
            label ++ " — cls",
            Cls.show(Cls.Pat(ApFunc)),
            Cls.show(cls),
          );
          Alcotest.check(testable_typ, label ++ " — ty", expected_arrow, ty);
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

/* The same program written with the sugar and with `fun`. Few names, so that
   functions, their parameters and free variables often share one. */
let gen_sugar_and_fun = (size: int): QCheck.Gen.t((string, string)) => {
  open QCheck.Gen;
  let sp = Printf.sprintf;
  let name = oneof_list(["f", "g", "x"]);
  let both = map(s => (s, s));
  /* A parameter: as an argument of the sugar, and of a `fun`. */
  let param =
    oneof([
      map(x => (sp("(%s)", x), x), name),
      map(x => (sp("(%s : Int)", x), sp("(%s : Int)", x)), name),
      map2(
        (x, y) => (sp("(%s, %s)", x, y), sp("(%s, %s)", x, y)),
        name,
        name,
      ),
      return(("()", "()")),
    ]);
  let rec go = size =>
    if (size <= 0) {
      both(name);
    } else {
      let smaller = go(size - 1);
      oneof_weighted([
        (1, both(name)),
        (
          1,
          map2(
            ((a, a'), (b, b')) =>
              (sp("(%s, %s)", a, b), sp("(%s, %s)", a', b')),
            smaller,
            smaller,
          ),
        ),
        (
          1,
          map2(
            (x, (e, e')) =>
              (sp("(fun %s -> %s)", x, e), sp("(fun %s -> %s)", x, e')),
            name,
            smaller,
          ),
        ),
        (
          4,
          {
            let* f = name;
            let* params =
              list_size(
                int_range(1, 3),
                oneof([
                  param,
                  return(("@<a>", "typfun a -> ")),
                  return(("@<b, a>", "typfun b, a -> ")),
                ]),
              );
            let* returns = bool;
            let* (def, def') = smaller;
            let+ (body, body') = smaller;
            let args = String.concat(List.map(~f=fst, params));
            let funs =
              String.concat(
                List.map(
                  ~f=
                    ((arg, p)) =>
                      String.is_prefix(arg, ~prefix="@")
                        ? p : sp("fun %s -> ", p),
                  params,
                ),
              );
            (
              sp(
                "(let %s%s%s = %s in %s)",
                f,
                args,
                returns ? " : Int" : "",
                def,
                body,
              ),
              sp(
                "(let %s = %s%s in %s)",
                f,
                funs,
                returns ? sp("(%s : Int)", def') : def',
                body',
              ),
            );
          },
        ),
      ]);
    };
  go(size);
};

/* Draw a definition with the calls that consume its parameters. Keep
   choosing from a small vocabulary so names can repeat and shadow. */
let gen_definition = {
  open QCheck.Gen;
  let+ keyword = oneof_list(["let f", "module F"])
  and+ item = bool
  and+ (before, first) =
    oneof_list([("", ""), ("(x : Int)", "(2)"), ("(x : c)", "@<Int>(2)")])
  and+ binders = oneof_list(["a", "a, b", "b, a", "a, a"])
  and+ after = bool
  and+ result = oneof_list(["", "a", "Int"])
  and+ body = oneof_list(["x", "1", "true"]);
  let name = String.suffix(keyword, 1);
  let params = before ++ "@<" ++ binders ++ ">" ++ (after ? "(x : a)" : "");
  let funs =
    (String.is_empty(before) ? "" : "fun " ++ before ++ " -> ")
    ++ "typfun "
    ++ binders
    ++ " -> "
    ++ (after ? "fun (x : a) -> " : "");
  let call =
    name
    ++ first
    ++ (
      switch (binders) {
      | "a" => "@<Int>"
      | "b, a" => "@<Bool, Int>"
      | _ => "@<Int, Bool>"
      }
    )
    ++ (after ? "(3)" : "");
  let program = binding =>
    item
      ? "let r = { "
        ++ keyword
        ++ binding
        ++ "; let v = "
        ++ call
        ++ " } in r.v"
      : keyword ++ binding ++ " in " ++ call;
  let asc = String.is_empty(result) ? "" : " : " ++ result;
  (
    program(params ++ asc ++ " = " ++ body),
    program(
      " = "
      ++ funs
      ++ (String.is_empty(result) ? body : "(" ++ body ++ asc ++ ")"),
    ),
  );
};

/* In a module header X is a binder. In an ordinary fun pattern it
   would be a constructor, so name the same parameter x there. */
let gen_module_argument = {
  open QCheck.Gen;
  let+ pair = bool
  and+ n = int_range(0, 9);
  let rest = pair ? ", y : a" : "";
  let args = pair ? ", 1" : "";
  let call = Printf.sprintf(" in M@<Int>({ let v = %d }%s)", n, args);
  (
    "module M@<a>(X : { let v : a }" ++ rest ++ ") = X.v" ++ call,
    "module M = typfun a -> fun (x : { let v : a }"
    ++ rest
    ++ ") -> x.v"
    ++ call,
  );
};

let definitions =
  QCheck.make(
    ~print=((s, l)) => s ++ "\n" ++ l,
    QCheck.Gen.oneof_weighted([
      (4, gen_definition),
      (1, gen_module_argument),
    ]),
  );

let roundtrip =
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    "printed parameter lists read back in both parsers",
    definitions,
    ((s, l)) => {
      let check = src => {
        let term = Test_Menhir.make_term_read(src);
        Test_Menhir.menhir_matches(term, src);
        Test_Menhir.check_printed_term(term);
        true;
      };
      check(s) && check(l);
    },
  );

/* The two headers place the same marks at different sites. */
let same_marks = (ms, ns) => {
  let count = (xs, m) => List.count(xs, ~f=equal_mark(m));
  List.for_all(ms @ ns, ~f=m => count(ms, m) == count(ns, m))
  || QCheck.Test.fail_reportf(
       "marks differ: %s vs %s",
       show_issue(Marks(ms)),
       show_issue(Marks(ns)),
     );
};

let marks_of = m => List.concat_map(marked(m), ~f=Info.marks_of);

/* What follows the binding structure of a term that is not elaborated sees
   the sugar as the `fun` it stands for. */
let sugar_binds_as_fun =
  QuickAndSlow.law(
    ~quick=5,
    ~parts=2,
    ~count=100,
    "function sugar binds as the fun it stands for",
    QCheck.make(
      ~print=((sugar, fn)) => sugar ++ "\nwith fun: " ++ fn,
      QCheck.Gen.(
        oneof([int_range(1, 3) >>= gen_sugar_and_fun, gen_definition])
      ),
    ),
    ((sugar, fn)) => {
      let (sugar, fn) = (AtOnce.exp(sugar), AtOnce.exp(fn));
      let substitute =
        Substitution.in_exp(
          Environment.of_bindings([
            ("f", AtOnce.exp("(x, g)")),
            ("x", AtOnce.exp("1")),
          ]),
        );
      let law = (what, holds) =>
        holds || QCheck.Test.fail_reportf("not the same: %s", what);
      let m_sugar = statics(sugar);
      let m_fn = statics(fn);
      law(
        "free_vars",
        List.equal(
          String.equal,
          Language.Exp.free_vars(sugar),
          Language.Exp.free_vars(fn),
        ),
      )
      && law("alpha equivalence", Equality.semantic.exp(sugar, fn))
      && law(
           "substitution",
           Equality.semantic.exp(substitute(sugar), substitute(fn)),
         )
      && law(
           "statics warnings",
           List.equal(
             String.equal,
             Test_UnusedWarnings.unused_warnings(m_sugar),
             Test_UnusedWarnings.unused_warnings(m_fn),
           ),
         )
      && same_marks(marks_of(m_sugar), marks_of(m_fn));
    },
  );

/* Compare the two statements after renaming a function and its parameter. */
let same_statement = (name, ~equal, theirs, ours) =>
  test_case(
    name,
    `Quick,
    () => {
      let statement = e => parse_exp("theorem t = (" ++ e ++ ") == 1 in ()");
      check(
        Alcotest.bool,
        name,
        equal,
        Equality.semantic.exp(statement(theirs), statement(ours)),
      );
    },
  );

let meaning = src => {
  let term = AtOnce.exp(src);
  let (m, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let marks = marks_of(m);
  (synthesized_type(m, term), marks, elab);
};

let parity =
  QuickAndSlow.law(
    ~quick=10,
    ~count=100,
    "short definitions have the type, errors and value of nested functions",
    definitions,
    ((s, l)) => {
      let (t, ms, e) = meaning(s);
      let (u, ns, d) = meaning(l);
      Alcotest.check(Alcotest.option(testable_typ), "type", u, t);
      ignore(same_marks(ms, ns));
      if (List.is_empty(ns)) {
        Test_Evaluator_Prelude.(
          Alcotest.check(dhexp_typ, "value", evaluate(d), evaluate(e))
        );
      };
      true;
    },
  );

let binding_tests =
  sugar_binds_as_fun
  @ [
    same_statement(
      "renaming a parameter in a theorem preserves its statement",
      ~equal=true,
      "let g(x) = x in g(1)",
      "let h(y) = y in h(1)",
    ),
    same_statement(
      "a function parameter in a theorem is free after the definition",
      ~equal=false,
      "let g(x) = 1 in x",
      "let g(y) = 1 in y",
    ),
  ];

let tests = (
  "Statics.FunctionSugar",
  [
    test_case(
      "a probe on a written header targets the name and delivers samples",
      `Quick,
      () =>
      List.iter(
        [
          "let f(x) = x in f(1)",
          "let f(x) : Int = x in f(1)",
          "let f@<a> = 1 in f@<Int>",
          "module F@<a>(x:a) : a = x in F@<Int>(1)",
          "{ let f@<a>(x:a) = x }",
          "{ module F(x:Int) = { let n = x } }",
        ],
        ~f=src => {
          open Language;
          let e = AtOnce.exp(src);
          let (header_id, name_id) =
            switch (e.term) {
            | Let(p, _, _)
            | Module([{ term: ModLet(p, _), _ }]) => (
                Pat.rep_id(p),
                Pat.rep_id(SugaredLet.binder(p)),
              )
            | ModuleExp(mp, _, _)
            | Module([{ term: ModuleMod(mp, _), _ }]) => (
                MPat.rep_id(mp),
                Pat.rep_id(SugaredLet.binder(MPat.to_pat(mp))),
              )
            /* Each fixture has one header at the root or as the only
               module item. Any other parse would test a different site. */
            | _ => Alcotest.fail(src)
            };
          let (m, elab) =
            Statics.mk(
              ~probe_ids=Id.Map.singleton(header_id, ()),
              CoreSettings.on,
              Builtins.ctx_init(Some(Int)),
              e,
            );
          switch (Id.Map.find_exn(m, Exp.rep_id(e))) {
          | InfoExp(info) =>
            Alcotest.(check(bool))(
              src ++ ": probe_targets non-empty",
              false,
              SubexpProbeTargets.equal(
                info.probe_targets,
                SubexpProbeTargets.empty,
              ),
            )
          | _ => Alcotest.fail(src)
          };
          /* Targeting the header resolves to the function name. */
          Alcotest.(check(list(string)))(
            src ++ ": target_subterm_ids resolves header to name",
            [Id.to_string(name_id)],
            Haz3lcore.ProbeTargets.target_subterm_ids(header_id, m)
            |> List.map(~f=Id.to_string),
          );
          /* Evaluating with a probe on either header_id or target_subterm_ids
             delivers the samples of the name. */
          let run_samples = probe_id => {
            let targets =
              Haz3lcore.CachedStatics.compute_targets(
                ~settings=CoreSettings.on,
                ~term=e,
                ~info_map=m,
                ~probe_ids=Id.Map.singleton(probe_id, ()),
              );
            let (_, state) =
              Evaluator.evaluate(
                ~eval_info=EvalInfo.of_targets(targets),
                ~env=Builtins.env_init,
                elab,
              );
            let probe_map =
              EvaluatorState.get_probes(state) |> Sample.Map.finalize;
            Dynamics.Map.lookup(
              FunctionSugar.sample_id(probe_id, m),
              probe_map,
            )
            |> Option.value(~default=[]);
          };
          Alcotest.(check(bool))(
            src ++ ": probing target_subterm_ids delivers samples",
            true,
            !List.is_empty(run_samples(name_id)),
          );
          Alcotest.(check(bool))(
            src ++ ": probing header_id directly delivers samples",
            true,
            !List.is_empty(run_samples(header_id)),
          );
        },
      )
    ),
    fully_consistent_typecheck(
      "a type parameter in a module parameter and a result signature",
      "type Ord(a) = { let x : a } in type Set(a) = { let v : a } in module IntOrd = { let x = 1 } in module MakeSet@<a>(X : Ord(a)) : Set(a) = { let v = X.x } in MakeSet@<Int>(IntOrd).v",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "a fold around an annotated parameter still binds a module",
      "module Copy(^^fold(X : { let v : Int })) = X in Copy({let v=1}).v",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "a fold on the name of a tuple parameter keeps the other bindings",
      "module A = { module F@<a>(^^fold(X) : {let v:a}, Y:Int) = X.v } in A.F@<Int>({let v=1}, 2)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "a module item exports the function alone",
      "module A = { module Make@<a>(x : a) = { let v = x } } in A.Make@<Int>(4).v",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "a module function quantifies its parameter types in order",
      "module M(x : b, y : a) = {let pair=(y,x)} in M@<Bool,Int>(true,1).pair",
      Some(prod([int(), bool()])),
    ),
    fully_consistent_typecheck(
      "explicit type arguments keep their order",
      "let first@<b, a>(x : a)(y : b) : a = x in first@<Bool, Int>(1)(true)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "recursive use sees the declared polymorphic result",
      "let f@<a>(x : a)(n : Int) : a = if n == 0 then x else f@<a>(x)(n - 1) in f@<Int>(1)(2)",
      Some(int()),
    ),
    fully_consistent_typecheck(
      "a free name before typfun is still quantified",
      "let f(x : b)@<a>(y : a) : b = x in f@<Int>(1)@<Bool>(true)",
      Some(int()),
    ),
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
      {|let f(x: Int)(y: Bool): Int = x in f(1)(2)|},
    ),
    inconsistent_typecheck(
      "curried: body using a later group at the wrong type is rejected",
      {|let f(x: Int)(y: Bool): Int = y in f(1)(true)|},
    ),
    inconsistent_typecheck(
      "curried: over-application is rejected",
      {|let f(x: Int)(y: Int): Int = x + y in f(1)(2)(3)|},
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
    /* ===== Error surfaces: inconsistent return-type annotation =====
       `f(...) : Int = "nope"` must produce at least one static error. */
    inconsistent_typecheck(
      "return type mismatch is rejected",
      {|let f(x: Int): Int = "nope" in f(1)|},
    ),
    /* ===== ID preservation =====
       Ensure every id in the surface term survives into the info map
       so downstream features (cursor, highlighting, explain-this) work. */
    info_map_preserves_ids(
      "type and value parameters of a module item",
      "{ module M@<a, b>(X : { let v : a })(y : b) : a = X.v }",
    ),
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
    /* ===== Module bodies ===== */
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
  ]
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=50,
      "All header prefixes capture the name even alongside ambient probes",
      QCheck.make(
        ~print=fst,
        QCheck.Gen.(
          let* n = int_range(1, 4);
          let+ annotate = bool;
          let args =
            List.init(n, ~f=i => Printf.sprintf("(x%d : a)", i))
            |> String.concat(~sep="");
          let src =
            "let f@<a>" ++ args ++ (annotate ? " : a" : "") ++ " = x0 in f";
          (src, n + 1 + (annotate ? 1 : 0))
        ),
      ),
      ((src, count)) => {
        open Language;
        let term = AtOnce.exp(src);
        let info_map = statics(term);
        let targets = (id, probe_all) =>
          Haz3lcore.CachedStatics.compute_targets(
            ~settings={
              ...CoreSettings.on,
              probe_all,
            },
            ~term,
            ~info_map,
            ~probe_ids=Id.Map.singleton(id, ()),
          );
        let prefixes =
          collect_ids(term)
          |> List.filter_map(~f=id =>
               Statics.Map.lookup_pat(id, info_map)
               |> Option.bind(~f=(info: Language.Info.pat) =>
                    Id.equal(id, Pat.rep_id(info.user_term))
                      ? SugaredLet.detect(info.user_term) : None
                  )
               |> Option.map(~f=((name, _, _)) =>
                    (id, Language.Pat.rep_id(name))
                  )
             );
        List.length(prefixes) == count
        && List.for_all(prefixes, ~f=((id, name)) =>
             Id.equal(FunctionSugar.sample_id(id, info_map), name)
             && List.for_all([false, true], ~f=all =>
                  Sample.equal_targets(targets(id, all), targets(name, all))
                )
           );
      },
    )
  @ binding_tests
  @ roundtrip
  @ parity,
);
