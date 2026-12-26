open Alcotest;
open Language;
open Test_Statics_Prelude;

module Written = Test_ImplicitQuantificationLaws;

let check_value = (src, expected) => {
  let (map, elaborated) = Test_Inference.checked(AtOnce.exp(src));
  check(list(string), src, [], messages(map));
  check(
    Test_Evaluator_Prelude.testable_exp(~ignore_constructor_types=true, ()),
    src,
    Written.result(snd(Test_Inference.checked(AtOnce.exp(expected)))),
    Written.result(elaborated),
  );
  elaborated;
};
let check_program = (~poly, src, expected) => {
  let elaborated = check_value(src, expected);
  let rec last = (e: Exp.t) =>
    switch (e.term) {
    | Let(_, _, { term: Let(_), _ } as body) => last(body)
    | Let(_, def, _) => Written.inserts(def)
    | _ => false
    };
  check(bool, src, poly, last(elaborated));
};

let functions = [
  (true, "let id(x) = x in id((?=7, known=3)).known", "3"),
  (
    true,
    "let f(x) = fun (n:Int) -> if n == 0 then x else f(x)(n - 1) in (f(3)(1),f(true)(2))",
    "(3,true)",
  ),
  (true, "let first(x,y) = x in first@<Int,Bool>(1,true)", "1"),
  (true, "let id(x) = x in if true then 0 else id(false)", "0"),
  (true, "let f(x) = if true then x else f(x) in f(2)", "2"),
  (true, "let id = fun x -> x in (id(1),id(true))", "(1,true)"),
  (true, "let id(x) = x in (id(1),id(true))", "(1,true)"),
  (true, "let id(x) = x in id@<Int>(2)", "2"),
  (true, "let id(x) = x in let copy = id in copy@<Int>(3)", "3"),
  (true, "let f(x) = (x,x) in f(1)", "(1,1)"),
  (true, "let f(x) = fun y -> x in f(1)(true)", "1"),
  (true, "let f(x) = let y = x in y in f(1)", "1"),
  (false, "let f(x) = x + 1 in if true then 0 else f(false)", "0"),
  (false, "let f(x) = (x + 1, x && true) in 0", "0"),
  (false, "let f(x) = x(x) in 0", "0"),
  (false, "let f(x) = x.a in f((a=2,b=3))", "2"),
  (false, "let f(x : ?) = x in (f(1),f(true))", "(1,true)"),
];

let composition = "let compose : (b -> c, a -> b) -> a -> c = fun (g,f) -> fun x -> g(f(x)) in ";
let compose = composition ++ "let id : a -> a = fun x -> x in ";
let with_id = composition ++ "let id = fun x -> x in ";
let take = "let take : ([a],Int) -> [a] = fun (xs,n) -> if n == 0 then [] else case xs | [] => [] | x :: ys => x :: take(ys,n - 1) end in ";
let computed = [
  (
    true,
    compose
    ++ "let h : a -> a = if true then compose(id,id) else id in (h(1),h(true))",
    "(1,true)",
  ),
  (
    true,
    compose
    ++ "let h : a -> a = (let u = 1 in compose(id,id)) in (h(1),h(true))",
    "(1,true)",
  ),
  (
    true,
    "let pair : (a,a) -> (a,a) = fun (x,y) -> (x,y) in let f(x) = x in let a1 = pair(f,f) in (fun (left,right) -> left(1))(a1@<Int>)",
    "1",
  ),
  (
    true,
    compose ++ "let both : a -> a = compose(id,id) in (both(1),both(true))",
    "(1,true)",
  ),
  (
    true,
    compose ++ "let both = compose(id,id) in (both(1),both(true))",
    "(1,true)",
  ),
  (true, compose ++ "let both = compose(id,id) in both@<Bool>(true)", "true"),
  (
    false,
    compose ++ "let both = compose@<?, ?, ?>(id,id) in (both(1),both(true))",
    "(1,true)",
  ),
  (
    false,
    compose ++ "let both : ? -> ? = compose(id,id) in (both(1),both(true))",
    "(1,true)",
  ),
  (
    false,
    compose ++ "let both = compose(id@<?>,id@<?>) in (both(1),both(true))",
    "(1,true)",
  ),
  (
    false,
    compose ++ "let both = compose(id@<?>,id) in (both(1),both(true))",
    "(1,true)",
  ),
  (
    true,
    take ++ "let first3 = take(_, 3) in first3([1, 2, 3, 4])",
    "[1,2,3]",
  ),
  (
    true,
    take
    ++ "let first3 = take(_, 3) in (first3([1, 2, 3, 4]), first3([\"a\"]))",
    "([1,2,3],[\"a\"])",
  ),
  (
    true,
    "let keep : ([a],Int) -> [a] = fun (l,n) -> l in let f = keep(_,3) in (f([1]),f([\"a\"]))",
    "([1],[\"a\"])",
  ),
  (
    true,
    "let f = if true then fun x -> x else fun x -> x in (f(1),f(true))",
    "(1,true)",
  ),
  (false, "let id : a -> a = fun x -> x in let x = id(3) in x+x", "6"),
];

let observed = [
  Test_Evaluator_Probes.probe_line_test(
    "computation repeated, both samples kept",
    "let f = (^^probe(3); fun x -> x) in (f(1), f(true))",
    [(0, ["3", "3"])],
  ),
  Test_Evaluator_Probes.probe_line_test(
    "ordinary computation keeps its single sample",
    "let f = (^^probe(3); fun (x : ?) -> x) in (f(1), f(true))",
    [(0, ["3"])],
  ),
];
let counts = (~uses, ~failures, ~unfinished, src) =>
  test_case(
    "tests in " ++ src,
    `Quick,
    () => {
      let (m, e) = Test_Inference.checked(AtOnce.exp(src));
      check(list(string), src, [], messages(m));
      let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, e);
      let results = TestResults.mk_results(EvaluatorState.get_tests(state));
      check(int, "one site", 1, results.total);
      check(int, "failed", failures, results.failing);
      check(int, "unfinished", unfinished, results.unfinished);
      check(
        int,
        "reports",
        uses,
        List.length(snd(List.hd_exn(results.test_map))),
      );
    },
  );
let reports = [
  test_case(
    "delayed sites follow the body across an edit",
    `Quick,
    () => {
      let body = AtOnce.exp("test true end");
      let edited = {
        ...body,
        term: AtOnce.exp("0").term,
      };
      let outer = AtOnce.exp("typfun a -> test true end");
      switch (outer.term) {
      | TypFun(_, inner, _) =>
        let all = TestMap.delayed(outer, TestMap.empty);
        check(int, "nested test", 1, List.length(TestMap.to_list(all)));
        check(
          bool,
          "one scan for both bodies",
          true,
          phys_equal(all, TestMap.delayed(inner, TestMap.empty)),
        );
      | _ => fail("expected a type function")
      };
      let sites = TestMap.delayed(body, TestMap.empty);
      check(int, "one site", 1, List.length(TestMap.to_list(sites)));
      check(
        bool,
        "shared sites",
        true,
        phys_equal(sites, TestMap.delayed(body, TestMap.empty)),
      );
      check(
        bool,
        "no sites",
        true,
        phys_equal(TestMap.empty, TestMap.delayed(edited, TestMap.empty)),
      );
    },
  ),
  counts(
    ~uses=2,
    ~failures=1,
    ~unfinished=0,
    "let f = fun x -> fun (n : Int) -> (test n == 0 end; x) in (f(1)(0),f(true)(1))",
  ),
  counts(
    ~uses=2,
    ~failures=0,
    ~unfinished=0,
    "let f = (test true end; fun x -> x) in (f(1),f(true))",
  ),
  counts(
    ~uses=2,
    ~failures=1,
    ~unfinished=0,
    "let f = (test false end; fun x -> x) in (f(1),f(true))",
  ),
  counts(
    ~uses=0,
    ~failures=0,
    ~unfinished=1,
    "let f = (test false end; fun x -> x) in 0",
  ),
  counts(
    ~uses=0,
    ~failures=0,
    ~unfinished=1,
    "let f = typfun a -> (test false end; fun (x : a) -> x) in 0",
  ),
];

let modules =
  [
    (
      "module M = { let id(x) = x } in (M.id@<Int>(1), M.id(true))",
      "(1,true)",
    ),
    (
      "module M = { let id = fun x -> x; let f = id(1) } in (M.f, M.id(true))",
      "(1,true)",
    ),
    (
      compose
      ++ "module M = { let both = compose(id,id) } in (M.both@<Int>(1), M.both(true))",
      "(1,true)",
    ),
    (
      "module M : { let id : ? -> ? } = { let id(x) = x } in (M.id(1), M.id(true))",
      "(1,true)",
    ),
  ]
  |> List.map(~f=((src, expected)) =>
       test_case(src, `Quick, () => ignore(check_value(src, expected)))
     );

let options = "let none : () -> Option(a) = fun () -> None in let length : [a] -> Int = fun xs -> 2 in ";
let shown = (prefix, name) =>
  test_case(
    "list inspected as Option(" ++ name ++ ")",
    `Quick,
    () => {
      let src = options ++ prefix ++ "length([none(), none()])";
      let (map, elab) = Test_Inference.checked(AtOnce.exp(src));
      check(list(string), src, [], messages(map));
      let info =
        List.find_exn(
          Test_ImplicitQuantificationDisplay.exp_infos_of_map(map), ~f=info =>
          switch (info.user_term.term) {
          | ListLit(_) => true
          | _ => false
          }
        );
      let text =
        Test_ImplicitQuantificationDisplay.(
          words(inspect_exp(~show_implicit_quantifiers=false, info))
        );
      check(
        bool,
        text,
        true,
        String.is_substring(
          String.filter(text, ~f=c => !Char.is_whitespace(c)),
          ~substring="[Option(" ++ name ++ ")]",
        ),
      );
      check(
        bool,
        "no runtime variable",
        false,
        Typ.is_open(info.elab_syn_ty),
      );
      if (String.is_empty(prefix)) {
        check(
          Test_Evaluator_Prelude.testable_exp(),
          src,
          AtOnce.exp("2"),
          Written.result(elab),
        );
      };
    },
  );
let inspector = [
  test_case("the open element type escapes from a definition", `Quick, () =>
    ignore(
      check_value(
        options
        ++ "let ns = [none(),none()] in (length(ns@<Int>),length(ns@<Bool>))",
        "(2,2)",
      ),
    )
  ),
  shown("", "a"),
  shown("typfun a -> ", "b"),
  test_case(
    "standalone identity",
    `Quick,
    () => {
      let term = AtOnce.exp("fun x -> x");
      let (m, e) = Test_Inference.checked(term);
      let info =
        Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(term), m));
      let text =
        Test_ImplicitQuantificationDisplay.(
          words(inspect_exp(~show_implicit_quantifiers=false, info))
        );
      check(string, "cursor", ": a -> a", text);
      check(bool, "no runtime type function", false, Written.inserts(e));
    },
  ),
];

/* Inputs are the generated closed data of Programs. Exercise the same
   uses through an unannotated, explicitly gradual or quantified binding.
   For each shape there are two independent definitions to exchange. */
module Incremental = Test_Evaluator_Incremental;
type example = {
  prelude: string,
  definition: string,
  calls: string,
  change_definition: bool,
};
let render = (~annotation="", ~swap=false, { prelude, definition, calls, _ }) => {
  let f = "let identity" ++ annotation ++ " = " ++ definition ++ " in ";
  let g = "let number = 731 in ";
  prelude ++ (swap ? g ++ f : f ++ g) ++ calls;
};
let example = (~small, rs) => {
  let (types, value, other) =
    if (small) {
      ("", "(None,1)", "(None,2)");
    } else {
      let { Programs.types, value, other, _ } =
        Programs.gen_typed(
          {
            ...Programs.running,
            size: 2,
          },
          rs,
        );
      (types, value, other);
    };
  let (prelude, definition) =
    Programs.pick(
      [
        ("", "fun x -> x"),
        ("", "fun x -> (let y = x in y)"),
        ("", "fun x -> let copy(y : a) = y in copy(x)"),
        ("", "if true then fun x -> x else fun y -> y"),
        (compose, "compose(id,id)"),
        (with_id, "if true then compose(id,id) else id"),
        (compose, "(let u = 1 in compose(id,id))"),
        ("let same : a -> a = fun x -> x in ", "fun x -> same(x)"),
      ],
      rs,
    );
  let arg = Programs.pick([value, other], rs);
  /* Even when one label is unfinished, a different known field
     of a tuple can still be observed. */
  let project = small || Programs.percent(25, rs);
  let first = Programs.via_identity(~project, "identity", arg);
  let calls = "(" ++ first ++ ", identity(true), identity(number))";
  {
    prelude: "type Before = Int in " ++ types ++ prelude,
    definition,
    calls,
    change_definition: !project && Programs.percent(50, rs),
  };
};
let exercise = p => {
  let initial = render(p);
  let base = render(~annotation=" : ? -> ?", p);
  let check_one = src => {
    let e = Programs.parse(src);
    let (m, elab) = Test_Inference.checked(e);
    if (String.equal(src, base)) {
      QCheck.assume(List.is_empty(messages(m)));
    };
    if (!List.is_empty(messages(m))) {
      QCheck.Test.fail_reportf(
        "%s\n%s",
        src,
        String.concat(messages(m), ~sep="\n"),
      );
    };
    (e, m, Written.result(elab));
  };
  let (_, _, original) = check_one(base);
  let (e, m, value) = check_one(initial);
  let compare = (src, other) =>
    if (!Test_Inference.same_result(value, other)) {
      QCheck.Test.fail_reportf(
        "different value for %s\n%s vs %s",
        src,
        Programs.show(value),
        Programs.show(other),
      );
    };
  let definition_of = m => {
    let info =
      List.find_exn(
        Test_ImplicitQuantificationDisplay.exp_infos_of_map(m), ~f=info =>
        switch (info.user_term.term) {
        | Let(p, _, _) => Poly.equal(Pat.get_var(p), Some("identity"))
        | _ => false
        }
      );
    let def =
      switch (info.user_term.term) {
      | Let(_, def, _) =>
        Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(def), m))
      | _ => assert(false)
      };
    def;
  };
  let shown = (def: Info.exp) =>
    Written.text_of(
      ~show_implicit_quantifiers=false,
      def.typ_ctx,
      def.syn_ty,
    );
  let def = definition_of(m);
  let text = shown(def);
  let same = (~same_type=true, src) => {
    let (_, m, other) = check_one(src);
    compare(src, other);
    if (same_type) {
      let again = shown(definition_of(m));
      if (!String.equal(text, again)) {
        QCheck.Test.fail_reportf(
          "different type for %s\n%s vs %s",
          src,
          text,
          again,
        );
      };
    };
  };
  if (Option.is_none(ImplicitQuantification.split_implicit_poly(def.syn_ty))) {
    QCheck.Test.fail_reportf("No quantifier for %s", text);
  };
  compare(base, original);
  same(~same_type=false, render(~annotation=" : " ++ text, p));
  same(initial);
  same(render(~swap=true, p));
  let (_, _, prev) = Incremental.eval_incr(e);
  /* Edit a use or replace the definition at the same site. In the
     second case the return type changes for two of the three calls. */
  let edited =
    p.change_definition
      ? Exp.map_term(
          ~f_exp=
            (continue, node) =>
              Id.equal(Exp.rep_id(node), Exp.rep_id(def.user_term))
                ? {
                  ...node,
                  term: AtOnce.exp("fun x -> 732").term,
                }
                : continue(node),
          e,
        )
      : Incremental.replace_int_lit(~from=731, ~to_=732, e);
  let (incremental, _, _) = Incremental.eval_incr(~prev, edited);
  let (fresh, _, _) = Incremental.eval_incr(Exp.replace_all_ids(edited));
  Test_Inference.same_result(incremental, fresh)
  || {
    let (cold, _, _) = Incremental.eval_incr(edited);
    QCheck.Test.fail_reportf(
      "changed definition %b, incremental %s vs cold %s vs new ids %s",
      p.change_definition,
      Programs.show(incremental),
      Programs.show(cold),
      Programs.show(fresh),
    );
  };
};
let laws =
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~slow_cases=QCheck.make(~print=p => render(p), example(~small=false)),
    "gradual and written definitions, fresh ids, order and edits",
    QCheck.make(~print=p => render(p), example(~small=true)),
    exercise,
  );

/* Two calls of the preceding function at one type. Use the evaluator's
   work counter so that the measurement is reproducible on another host.
   The pair builder returns one component to keep the result size constant. */
let cost = () => {
  let measure = (shape, n) => {
    let tree = String.equal(shape, "tree");
    let prefix =
      tree
        ? "let pair : (a,a) -> (a,a) = fun (x,y) -> (x,y) in let f(x) = x in "
        : "let pair : (a -> a, a -> a) -> a -> a = fun (x,y) -> x in let f(x) = x in ";
    let previous = i => i == 0 ? "f" : "a" ++ Int.to_string(i);
    let body =
      List.init(
        n,
        ~f=i => {
          let before = previous(i);
          let after = previous(i + 1);
          tree || String.equal(shape, "pair")
            ? Printf.sprintf(
                "let %s = pair(%s,%s) in ",
                after,
                before,
                before,
              )
            : Printf.sprintf(
                "let %s(x) = %s(%s(x)) in ",
                after,
                before,
                before,
              );
        },
      )
      |> String.concat;
    let force =
      tree ? "let _ = " ++ previous(n) ++ " in 1" : previous(n) ++ "(1)";
    let text = prefix ++ body ++ force;
    let exp = AtOnce.exp(text);
    let (m, e) = Test_Inference.checked(exp);
    check(list(string), text, [], messages(m));
    let eval_info = StandaloneProgram.eval_info(m);
    let run = prev => {
      switch (
        Evaluator.evaluate_counting_work_limited(
          ~step_limit=3000000,
          ~prev,
          ~eval_info,
          ~env=Builtins.env_init,
          e,
        )
      ) {
      | None => failf("exceeded budget at %s %d", shape, n)
      | Some(((v, state), work)) =>
        check(
          Test_Evaluator_Prelude.testable_exp(),
          shape,
          AtOnce.exp("1"),
          v,
        );
        (state.incr_eval, work);
      };
    };
    let (prev, cold) = run(IncrEval.empty);
    let (_, warm) = run(prev);
    Stdio.printf("%s depth %d cold %d warm %d\n%!", shape, n, cold, warm);
  };
  List.iter([1, 4, 8], ~f=measure("tree"));
  List.iter(["pair", "nested"], ~f=shape =>
    List.iter([1, 4, 8, 10], ~f=measure(shape))
  );
};

let reused = (~prefix="", n: int) => {
  /* The solver sees one program. Build the list out of short chains
     to avoid depending on the editor's parse of a 25 kB paste. */
  let width = Int.min(50, n);
  let group = start => {
    let text =
      List.init(width, ~f=i =>
        Printf.sprintf(
          "let f%d = fun x -> (x,%d) in\n",
          i,
          start * width + i + 1000,
        )
      )
      |> String.concat;
    AtOnce.exp(prefix ++ text ++ "0");
  };
  let groups = List.init(n / width, ~f=group);
  let program =
    Exp.fresh(ListLit((groups, Typ.fresh(Unknown(SynSwitch)))));
  let changed =
    Incremental.replace_int_lit(~from=1000 + n / 2, ~to_=9999, program);
  let (old, _) = Test_Inference.checked(program);
  let (edited, _) = Test_Inference.checked(changed);
  check(list(string), "edited", [], messages(edited));
  /* A fresh pass over the tuple allocates a fresh elaboration. The
     surrounding function is named again at the let, so inspect its body. */
  let count =
    Id.Map.fold(old, ~init=0, ~f=(~key as id, ~data as info, total) =>
      switch (info, Statics.Map.lookup_exp(id, edited)) {
      | (
          InfoExp({ user_term: { term: Tuple(_), _ }, elab_term, _ }),
          Some(new_),
        )
          when
            Id.equal(id, Info.id_of(info))
            && phys_equal(elab_term, new_.elab_term) =>
        total + 1
      | _ => total
      }
    );
  check(int, "unchanged bodies retained", n - 1, count);
};
/* Keep the definition and all its ids. Change the alias it reads,
   directly, through another name, or not at all. */
let alias_edits =
  QuickAndSlow.law(
    ~quick=2,
    ~count=24,
    "statics after editing an earlier type agrees with fresh ids",
    QCheck.make(
      ~print=Fn.id,
      rs => {
        let ty = Programs.pick(["T", "U", "Int"], rs);
        let n = QCheck.Gen.int_bound(20, rs);
        Printf.sprintf(
          "type T = Int in type U = T in let f(x) = (x,(%d : %s)) in f(true)",
          n,
          ty,
        );
      },
    ),
    src => {
      let program = AtOnce.exp(src);
      let _ = Test_Inference.checked(program);
      let edited: Exp.t =
        switch (program.term) {
        | TyAlias(p, ty, rest) => {
            ...program,
            term:
              TyAlias(
                p,
                {
                  ...ty,
                  term: Atom(Bool),
                },
                rest,
              ),
          }
        | _ => fail("alias expected")
        };
      let check_one = term => {
        let (m, e) = Test_Inference.checked(term);
        (
          List.sort(messages(m), ~compare=String.compare),
          Written.result(e),
        );
      };
      let (marks, v) = check_one(edited);
      let (fresh, w) = check_one(Exp.replace_all_ids(edited));
      List.equal(String.equal, marks, fresh)
      && Test_Inference.same_result(v, w);
    },
  );

let reuse = [
  test_case("reuse across a literal edit after a type", `Quick, () =>
    reused(~prefix="type T = Int in ", 4)
  ),
  test_case("reuse across a literal edit", `Quick, () => reused(4)),
  test_case("1,000 definitions and one edit", `Slow, () => reused(1000)),
];

let nested_error = depth => {
  let rec loop = (i, arg) =>
    if (i == depth) {
      "(" ++ arg ++ ", oops)";
    } else {
      let n = Int.to_string(i);
      "let f"
      ++ n
      ++ " = fun x"
      ++ n
      ++ " -> "
      ++ loop(i + 1, "x" ++ n)
      ++ " in f"
      ++ n
      ++ "("
      ++ arg
      ++ ")";
    };
  loop(0, "true");
};

let measurements = () => {
  let timed = f => {
    let t = Stdlib.Sys.time();
    let _ = f();
    (Stdlib.Sys.time() -. t) *. 1000.;
  };
  let measure = (label, f) => {
    let runs = List.init(5, ~f=_ => f());
    let median = l => List.nth_exn(List.sort(l, ~compare=Float.compare), 2);
    Stdio.printf(
      "%s %.2f %.2f ms\n%!",
      label,
      median(List.map(runs, ~f=fst)),
      median(List.map(runs, ~f=snd)),
    );
  };
  List.iter(
    ["", "type T = Int in "],
    ~f=prefix => {
      let program =
        AtOnce.exp(
          prefix
          ++ String.concat(
               List.init(100, ~f=i =>
                 Printf.sprintf("let f%d = fun x -> (x,%d) in ", i, i + 1000)
               ),
             )
          ++ "0",
        );
      measure(
        prefix ++ "100 cold/edit",
        () => {
          let e = Exp.replace_all_ids(program);
          let edited = Incremental.replace_int_lit(~from=1050, ~to_=9999, e);
          let cold = timed(() => Test_Inference.checked(e));
          (cold, timed(() => Test_Inference.checked(edited)));
        },
      );
    },
  );
  let mistake = AtOnce.exp(nested_error(7));
  measure("seven nested", () => {
    let e = Exp.replace_all_ids(mistake);
    (timed(() => Test_Inference.checked(e)), 0.);
  });
  let pairs = List.init(60, ~f=_ => "(1,2)") |> String.concat(~sep=",");
  let (m, e) =
    Test_Inference.checked(
      AtOnce.exp(
        "let go = fun (n : Int) -> if n < 1 then 0 else let h = fun x -> (let y = ("
        ++ pairs
        ++ ") in x) in 1 + go(n - 1) in go(100)",
      ),
    );
  check(list(string), "loop", [], messages(m));
  measure("100 closures", () => (timed(() => Written.result(e)), 0.));
};

let repairs = [
  test_case("timings", `Slow, measurements),
  test_case("independent marks preserve every enclosing scheme", `Quick, () => {
    List.iter(
      [
        (3, nested_error(3)),
        (
          3,
          "let f = fun x -> x in let g = fun y -> f(y) in let h = fun z -> (g(z),oops) in h(1)",
        ),
        (
          2,
          "let outer = fun x -> let inner = fun y -> (y,true + 1) in inner(x) in outer(1)",
        ),
      ],
      ~f=((expected, src)) => {
        let program = AtOnce.exp(src);
        let (m, _) = Test_Inference.checked(program);
        check(
          bool,
          "pre-existing error",
          true,
          !List.is_empty(messages(m)),
        );
        let definitions = ref(0);
        let f_exp = (continue, node: Exp.t) => {
          switch (node.term) {
          | Let(_, def, _) =>
            incr(definitions);
            let info =
              Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(def), m));
            check(
              bool,
              src,
              true,
              Option.is_some(
                ImplicitQuantification.split_implicit_poly(info.syn_ty),
              ),
            );
          | _ => ()
          };
          continue(node);
        };
        ignore(Exp.map_term(~f_exp, program));
        check(int, "definitions", expected, definitions^);
      },
    )
  }),
  test_case(
    "the marked sibling does not change id(1)",
    `Quick,
    () => {
      let (m, _) =
        Written.checked("let id(x) = x in let a = (id(1),oops) in a");
      check(bool, "unbound", true, !List.is_empty(messages(m)));
      let info =
        List.find_exn(
          Test_ImplicitQuantificationDisplay.exp_infos_of_map(m), ~f=info =>
          switch (info.user_term.term) {
          | Ap(_) => true
          | _ => false
          }
        );
      check(
        string,
        "call",
        "Int",
        Written.text_of(
          ~show_implicit_quantifiers=false,
          info.typ_ctx,
          info.syn_ty,
        ),
      );
    },
  ),
];

let patterns =
  List.map(
    [
      "let f = fun (x,_) -> x in f@<Int,Bool>(1,true)",
      "let f = fun ((x,y),z) -> x in f@<Int,Bool,Int>((1,true),3)",
      "let rep = fun x -> fun (n:Int) -> if n == 0 then [] else x :: rep(x)(n - 1) in case rep@<Int>(1)(2) | x :: xs => x | [] => 0 end",
      "let nil : () -> [a] = fun () -> [] in let e = nil() in let l : [Int] = e@<Int> in 1",
      "module M : { let n : Int } = { let id = fun x -> x; let n = if id@<Bool>(true) then id@<Int>(1) else 0 } in M.n",
    ],
    ~f=src =>
    test_case(src, `Quick, () => ignore(check_value(src, "1")))
  );
let write_back =
  List.map(
    ["if true then compose(id,id) else id", "(let u = 1 in compose(id,id))"],
    ~f=definition =>
    test_case("write " ++ definition, `Quick, () =>
      ignore(
        exercise({
          prelude: with_id,
          definition,
          calls: "(identity(1),identity(true))",
          change_definition: false,
        }),
      )
    )
  );
/* The two open decisions in reading-generalize. Keep each example
   separate from the random run, so a change of policy is visible. */
let open_questions = [
  /* Open 2a. The known argument wins and the dynamic Bool fails its cast. */
  test_case(
    "2a: a dynamic argument beside a known one",
    `Quick,
    () => {
      let (m, e) = Written.checked(Programs.pick_dynamic(1));
      check(
        bool,
        "Int at the condition",
        true,
        List.exists(
          messages(m),
          ~f=String.is_substring(_, ~substring="Bool"),
        ),
      );
      let result = Programs.show(Written.result(e));
      check(
        bool,
        result,
        true,
        String.is_substring(result, ~substring="Int"),
      );
    },
  ),
  /* Open 2b. An ascription does not specialize a whole module's member. */
  test_case(
    "2b: a polymorphic member at a monomorphic signature",
    `Quick,
    () => {
      let (m, e) = Written.checked(Programs.as_module(1));
      check(bool, "marked signature", true, !List.is_empty(messages(m)));
      check(
        Test_Evaluator_Prelude.testable_exp(),
        "call",
        AtOnce.exp("1"),
        Written.result(e),
      );
    },
  ),
];

let compatibility = {
  let checked = QuickAndSlow.aim("accepted before generalization");
  let arb = size => {
    let rec draw = rs => {
      let (src, _, _) as p = Programs.compatibility(size, rs);
      size == 1 && String.length(src) > 140 ? draw(rs) : p;
    };
    QCheck.make(~print=((s, _, _)) => s, draw);
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~aims=[checked],
    ~slow_cases=arb(3),
    "base programs keep their values except 2a (known beside ?) and 2b (module as value)",
    arb(1),
    ((src, question, n)) => {
      let both = exp => {
        let (m, e) = Statics.without_generalization(Written.ctx, exp);
        let (m', e') = Test_Inference.checked(exp);
        (
          messages(m),
          Written.result(e),
          messages(m'),
          Written.result(e'),
        );
      };
      let (base, v, marks, w) = both(Programs.parse(src));
      QCheck.assume(List.is_empty(base));
      QuickAndSlow.reach(checked);
      /* A returned closure can carry the extra type binder and casts.
         Compare what ran, including the results of calls and all data,
         as the evaluator/stepper law does. */
      let observed = Test_Evaluator_Properties.evaluated_parts;
      if (!List.is_empty(marks)
          || !Test_Inference.same_result(observed(v), observed(w))) {
        QCheck.Test.fail_reportf(
          "%s\n%s\nbefore %s\nafter %s",
          src,
          String.concat(~sep="\n", marks),
          Programs.show(v),
          Programs.show(w),
        );
      };
      /* Exercise the exceptions on their own, never use either to
         excuse another difference in the program drawn above. */
      switch (question) {
      | None => true
      | Some(which) =>
        let src =
          switch (which) {
          | Known_and_dynamic => Programs.pick_dynamic(n)
          | Module_as_value => Programs.as_module(n)
          };
        let (base, v, marks, w) = both(AtOnce.exp(src));
        List.is_empty(base)
        && !List.is_empty(marks)
        && (
          switch (which) {
          | Known_and_dynamic => !Test_Inference.same_result(v, w)
          | Module_as_value => Test_Inference.same_result(v, w)
          }
        );
      };
    },
  );
};

let tests = (
  "Generalization",
  open_questions
  @ compatibility
  @ write_back
  @ patterns
  @ repairs
  @ alias_edits
  @ reuse
  @ [test_case("cost of repeated uses", `Slow, cost)]
  @ laws
  @ [
    test_case(
      "a definition edited beside an empty case",
      `Quick,
      () => {
        let e =
          AtOnce.exp(
            "let id(x) = 1 in (id(false),fun x : Void -> case x end)",
          );
        let (_, _, prev) = Incremental.eval_incr(e);
        let edited = Incremental.replace_int_lit(~from=1, ~to_=2, e);
        let (cached, _, _) = Incremental.eval_incr(~prev, edited);
        let (cold, _, _) = Incremental.eval_incr(edited);
        check(
          Test_Evaluator_Prelude.testable_exp(),
          "after edit",
          cold,
          cached,
        );
      },
    ),
  ]
  @ inspector
  @ observed
  @ reports
  @ modules
  @ List.map(functions @ computed, ~f=((poly, src, expected)) =>
      test_case(src, `Quick, () => check_program(~poly, src, expected))
    ),
);
