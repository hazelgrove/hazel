open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* Performance budgets: the work an evaluation does, counted and held to a
   budget, so that CI fails on a performance regression.

   The work is the steps the evaluator's trampoline actually takes
   (Evaluator.evaluate_counting_work), and the nodes it builds (each term
   made fresh, copied or rewrapped, IdTagged.built): a step that copies a
   whole value is one step but many nodes. Counts, not times: it is the same
   on every machine and every run, so a budget can fail CI without false
   alarms. Wall time on GitHub's shared runners varies by 10-40% from run
   to run, too much to fail a build on. What a count cannot see is a step
   that got slower; timings are left to reports.

   Probe budgets count every piece the printer builds, including failed
   trials. This catches both too many trials and a single enormous one.

   The editor budgets include the tiles remolded for a key typed and
   function calls on cold parses and paste. Allow some headroom for
   hash table lookups, which depend on the random part of fresh ids.

   Each budget is a ratchet. Over it is a regression: find it, or raise the
   budget with the reason in the commit. Well under it (by more than a
   quarter) means the budget is stale: lower it in the same change, which
   records the improvement. */

let replace_int_lit = Test_Evaluator_Incremental.replace_int_lit;

/* Evaluate as the eval worker does, with the incremental cache of a
   previous run if there is one: the result, the cache, and the work (its
   steps, and the nodes it built). */
let work_and_nodes =
    (~prev: EvaluatorState.incr_eval=IncrEval.empty, exp: Exp.t)
    : (Exp.t, EvaluatorState.incr_eval, int, int) => {
  let (elab, eval_info) = StandaloneProgram.prepare(exp);
  let before = IdTagged.built^;
  let ((result, state), steps) =
    Evaluator.evaluate_counting_work(
      ~prev,
      ~eval_info,
      ~env=Builtins.env_init,
      elab,
    );
  (result, state.incr_eval, steps, IdTagged.built^ - before);
};
let work = (~prev=?, exp: Exp.t): (Exp.t, EvaluatorState.incr_eval, int) => {
  let (result, cache, steps, _) = work_and_nodes(~prev?, exp);
  (result, cache, steps);
};

type work_kind =
  | Steps
  | Nodes
  | Tiles
  | Printed
  | Calls
  | Searched;

let within_budget =
    (name: string, ~what=Steps, ~budget: int, count: int): unit => {
  let what =
    switch (what) {
    | Steps => "steps"
    | Nodes => "nodes"
    | Tiles => "tiles remolded"
    | Printed => "pieces printed"
    | Calls => "calls"
    | Searched => "pieces searched"
    };
  /* in the test's log, so a run shows where each count stands */
  Printf.printf("PERF %s: %d %s (budget %d)\n", name, count, what, budget);
  if (count > budget) {
    failf(
      "%s: %d %s, over its budget of %d. A performance regression: find it, or raise the budget, with the reason in the commit.",
      name,
      count,
      what,
      budget,
    );
  } else if (count * 4 < budget * 3) {
    failf(
      "%s: %d %s, more than a quarter under its budget of %d. An improvement: lower the budget to about %d.",
      name,
      count,
      what,
      budget,
      count * 11 / 10,
    );
  };
};

/* Recursion, list traversals and case matches: bench/eval-bench.hz, smaller
   (it is timed by `hazel bench-eval`; this counts it). `k` is the literal
   an edit changes, after all the work. */
let program = (~rounds: int, ~fib: int) =>
  Printf.sprintf(
    {|let fib : Int -> Int =
  fun n -> if n < 2 then n else fib(n - 1) + fib(n - 2)
in
let range : Int -> [Int] =
  fun n -> if n == 0 then [] else n::range(n - 1)
in
let map : ((Int -> Int), [Int]) -> [Int] =
  fun (f, xs) ->
    case xs
    | [] => []
    | hd::tl => f(hd)::map(f, tl)
    end
in
let sum : [Int] -> Int =
  fun xs ->
    case xs
    | [] => 0
    | hd::tl => hd + sum(tl)
    end
in
let step : Int -> Int =
  fun acc ->
    let ns = range(40) in
    acc + sum(map(fun x -> x * 2, ns)) + fib(%d)
in
let go : (Int, Int) -> Int =
  fun (i, acc) -> if i == 0 then acc else go(i - 1, step(acc))
in
let total = go(%d, 0) in
let k = 1000 in
total + k|},
    fib,
    rounds,
  );

/* Parsed once, shared by the tests that budget it */
let benchmark = lazy(parse_exp(program(~rounds=3, ~fib=10)));

let cold_test = () => {
  let (result, _, steps) = work(Lazy.force(benchmark));
  check(dhexp_typ, "the program's value", parse_exp("6085"), result);
  /* 206,834 steps on 2026-10-12; 96,438 on 2026-11-03, once a value
     already done no longer bounces through the trampoline and a bind
     that only passes a value through is skipped; 96,444 on 2026-12-12,
     after merging dev */
  within_budget("cold run", ~budget=106_000, steps);
};

/* An edit after all the work, to a literal nothing else reads: the
   evaluator should reuse `total` and do almost nothing. It is the failure
   issues 004 and 005 kept finding by hand: a change re-evaluating
   everything (the woods' 610,670 steps on every change), invisible to
   tests that check only the answer. */
let edit_test = () => {
  let exp = Lazy.force(benchmark);
  let (_, prev, cold) = work(exp);
  let edited = replace_int_lit(~from=1000, ~to_=2000, exp);
  let (result, _, steps) = work(~prev, edited);
  check(dhexp_typ, "the edited program's value", parse_exp("7085"), result);
  /* 378 steps on 2026-10-12: `total` reused; 270 on 2026-11-03, with
     fewer trampoline bounces */
  within_budget("re-run after an edit", ~budget=300, steps);
  /* whatever the budgets, an edit like this costs a small part of a run */
  check(
    bool,
    Printf.sprintf(
      "the edit's %d steps are under 5%% of a run's %d",
      steps,
      cold,
    ),
    true,
    steps * 20 < cold,
  );
};

/* The nodes a cold run and a re-run build: what the step budgets above
   count, counted as nodes */
let nodes_test = () => {
  let exp = Lazy.force(benchmark);
  let (_, prev, _, cold) = work_and_nodes(exp);
  /* 15,912 nodes on 2026-12-25: a recursive call no longer binds its
     fixpoint again. 16,808 on 2026-12-24, a type in a walked term built once.
     17,738 on 2026-12-20, after merging dev (#3011: the one
     Substitution.in_exp an evaluation makes, Evaluator.finish's, first
     walks its value for Exp.free_vars, with map_term, one node more).
     17,737 on 2026-12-18, with the nodes built through
     IdTagged.FreshGrammar counted (301 of them; 17,436 without). 17,466 on 2026-12-14, map_term's rebuilds counted (17,464
     without, 2026-10-16) */
  within_budget("nodes: cold run", ~what=Nodes, ~budget=17_500, cold);
  let edited = replace_int_lit(~from=1000, ~to_=2000, exp);
  let (_, _, _, rerun) = work_and_nodes(~prev, edited);
  /* 204 nodes on 2026-12-25: each two expressions and types are compared once
     in an evaluation, and annotations with them, without a walk of their own.
     480 the same day, without that: a walk over a term skips the types in it
     that hold no expression (#2891).
     767 the same day, without either: the evaluator notes what it reuses as it goes,
     so the program is no longer walked once before that to find it.
     1,322 the same day: a variable's type is compared in full at every
     read, as comparing no longer replaces the new type by the old one.
     1,112 on 2026-12-23: a variable's type was compared in full once in
     each pass, but at a recursive definition its annotation is compared too.
     1,128 on 2026-12-22: the reuse check now compares the types that
     annotated variables have too, a few nodes for each variable read (the
     steps are the same 270).
     792 nodes on 2026-12-24: a walk over a term skips the types in it that hold
     no expression (#2891), and a cache hit copies the whole fixpoint of a
     recursive let, its binder's type included, not only the function in it
     (#2892).
     800 on 2026-12-20, after merging dev (#3011, as above). 799
     on 2026-12-18, with the nodes built through IdTagged.FreshGrammar
     counted (52 of them). 747 on 2026-12-14,
     map_term's rebuilds counted: the re-run copies subtrees with
     map_term, which the count missed (90 without, 2026-10-16) */
  within_budget(
    "nodes: re-run after an edit",
    ~what=Nodes,
    ~budget=224,
    rerun,
  );
};

/* The type of an annotated variable is part of what is compared to reuse an
   expression that reads it. An evaluation compares it once, so the nodes are
   49, 6 for each constructor of the type and 5 for each read: 389 on
   2026-12-25. When each read compared it, it was 19,529. */
let annotated_reads_test = () => {
  let constructors =
    List.init(40, ~f=i => Printf.sprintf("C%d(Int, String, [Int])", i))
    |> String.concat(~sep=" + ");
  let reads =
    List.init(20, ~f=i => Printf.sprintf("let r%d = [x] in ", i))
    |> String.concat;
  let exp =
    parse_exp(
      Printf.sprintf(
        "type T = %s in let x : T = C0(1, \"a\", [1]) in %slet k = 7 in (r19, k)",
        constructors,
        reads,
      ),
    );
  let (_, prev, _) = work(exp);
  let (_, _, _, rerun) =
    work_and_nodes(~prev, replace_int_lit(~from=7, ~to_=8, exp));
  within_budget(
    "nodes: re-run with an annotated variable read 20 times",
    ~what=Nodes,
    ~budget=428,
    rerun,
  );
};

/* A list of labeled tuples passed again and again through a typed
   parameter, the tail at each call too: data that already has the type
   should cross as itself (#2679). Before #2679 each crossing copied the
   list, cell by cell and field by field: one step, so the step budgets
   cannot see it. Measured 2026-10-16, before #2679 this program took
   the same 195,319 steps but built 27,777 nodes, not 21,155, and would
   fail its budget. */
let typed_rows = (~n: int, ~passes: int) =>
  Printf.sprintf(
    {|let rows : [(a=Int, b=Int)] = [%s] in
let count : [(a=Int, b=Int)] -> Int =
  fun xs ->
    case xs
    | [] => 0
    | _::tl => 1 + count(tl)
    end
in
let go : Int -> Int =
  fun i -> if i == 0 then 0 else count(rows) + go(i - 1)
in
go(%d)|},
    String.concat(
      ~sep=", ",
      List.init(n, ~f=i => Printf.sprintf("(a=%d, b=%d)", i, i * 2)),
    ),
    passes,
  );

let typed_test = () => {
  let (result, _, steps, nodes) =
    work_and_nodes(parse_exp(typed_rows(~n=100, ~passes=10)));
  check(dhexp_typ, "the program's value", parse_exp("1000"), result);
  /* 195,319 steps on 2026-10-16: the same with or without #2679, which is
     the point of the nodes budget above, but a step regression here
     should still fail. 92,469 on 2026-12-18, after merging dev: a value
     already done no longer bounces through the trampoline (#2793), as
     in the cold run */
  within_budget("typed rows", ~budget=102_000, steps);
  /* 13,424 nodes on 2026-12-25 (as in the cold run). 14,436 on 2026-12-24: a list that carries the type it is cast to
     is not gone through. 21,164 on 2026-12-20, after merging dev (#3011, as in the
     cold run). 21,163 on 2026-12-18, with the nodes built through
     IdTagged.FreshGrammar counted (21 of them; 21,142 without). 21,157 on 2026-12-14, with #2679 and map_term's rebuilds
     counted (21,155 without, 2026-10-16) */
  within_budget("nodes: typed rows", ~what=Nodes, ~budget=14_800, nodes);
};

/* Mutual recursion: a call unrolls the fixpoint and projects each function
   from it by a `let` of the pattern (Transition's FixF). A pattern that casts
   the tuple again there casts every function at every call. */
let mutual_recursion = (~binder="(e, o)", calls: int) =>
  Printf.sprintf(
    {|let %s = (
  fun n -> if n == 0 then true else o(n - 1),
  fun n -> if n == 0 then false else e(n - 1)) in
e(%d)|},
    binder,
    calls,
  );

let mutual_test = () => {
  let work = (~binder=?, ()) => {
    let (result, _, steps, nodes) =
      work_and_nodes(parse_exp(mutual_recursion(~binder?, 200)));
    check(dhexp_typ, "the program's value", parse_exp("true"), result);
    (steps, nodes);
  };
  let (steps, nodes) = work();
  /* 27,349 steps and 4,225 nodes on 2026-12-25 (as in the cold run); with the
     binder's type on the projecting pattern too, twice the nodes */
  within_budget("mutual recursion", ~budget=29_000, steps);
  within_budget("nodes: mutual recursion", ~what=Nodes, ~budget=4_650, nodes);
  /* 2892/F17: wherever the types are written, no call casts to them. With a
     cast at each call it was 9,043 nodes. */
  List.iter(
    [
      "(e, o) : (Int -> Bool, Int -> Bool)",
      "(e : Int -> Bool, o : Int -> Bool)",
      "((e : Int -> Bool), o)",
      "^^fold((e : Int -> Bool, o : Int -> Bool))",
    ],
    ~f=binder => {
      let (_, annotated) = work(~binder, ());
      within_budget(
        "nodes: mutual recursion, " ++ binder,
        ~what=Nodes,
        ~budget=nodes * 11 / 10,
        annotated,
      );
    },
  );
};

/* A list of a sum type that grows by a constructor at each call, through a typed
   parameter: a value that has the type already is not gone through. When it was,
   this program took the same steps but built 1,959,272 nodes, and overflowed a
   stack of the usual size. */
let growing_argument_test = () => {
  let (result, _, steps, nodes) =
    work_and_nodes(
      AtOnce.exp(
        {|type L = + Nil + Cons(Int, L) in
let mk : (Int, L) -> L =
  fun (n, acc) -> if n == 0 then acc else mk(n - 1, Cons(n, acc))
in
let len : (L, Int) -> Int =
  fun (l, n) -> case l | Nil => n | Cons(_, l) => len(l, n + 1) end
in
len(mk(800, Nil), 0)|},
      ),
    );
  check(dhexp_typ, "the program's value", parse_exp("800"), result);
  /* 203,505 steps and 32,868 nodes on 2026-12-25 */
  within_budget("a growing argument", ~budget=224_000, steps);
  within_budget(
    "nodes: a growing argument",
    ~what=Nodes,
    ~budget=36_200,
    nodes,
  );
};

/* A list of a sum type goes to a sum type that says less and back, again and
   again. It still has its own type, so it is not gone through, also where that
   has a tuple of one label, which a cast may lift a value into: each round builds
   as many nodes for a long list as for a short one. */
let there_and_back_test = () => {
  let nodes = (~n, ~rounds, decls, field, value) => {
    let (_, _, _, nodes) =
      work_and_nodes(
        AtOnce.exp(
          Printf.sprintf(
            {|%stype L = + Nil + Cons(%s, L) in
type S = + Nil + Cons(?, S) in
let mk : (Int, L) -> L =
  fun (n, acc) -> if n == 0 then acc else mk(n - 1, Cons(%s, acc))
in
let there : S -> S = fun l -> l in
let back : L -> L = fun l -> l in
let go : (Int, L) -> L =
  fun (n, l) -> if n == 0 then l else go(n - 1, back(there(l)))
in
case go(%d, mk(%d, Nil)) | Nil => 0 | Cons(_, _) => 1 end|},
            decls,
            field,
            value,
            rounds,
            n,
          ),
        ),
      );
    nodes;
  };
  List.iter(
    [
      ("", "Int", "n"),
      ("", "(a=Int)", "(a=n)"),
      ("type R = (a = R -> Int) in\n", "R", "(? : R)"),
      ("type U = (_ = U -> Int) in\n", "((a=Int), U)", "((a=n), (? : U))"),
      (
        "type F(a) = + Z + Succ(a, F(a)) in\ntype T = F(T) in\n",
        "((a=Int), T)",
        "((a=n), Z)",
      ),
    ],
    ~f=((decls, field, value)) => {
      let of_rounds = n =>
        nodes(~n, ~rounds=20, decls, field, value)
        - nodes(~n, ~rounds=10, decls, field, value);
      /* The first evaluation of all builds what later ones find built. */
      ignore(of_rounds(1));
      check(int, "a list of " ++ field, of_rounds(5), of_rounds(50));
    },
  );
};

/* An element is added to a list of a type that says more than the program does
   by then: `B` holds what it is given. None of the list's elements would be
   changed by a cast to what the program says, so none is looked at, and an add
   builds as many nodes for a long list as for a short one. When each was cast,
   it built some for each element. The same for a cast of the list. The adds are
   written out, as evaluation remembers what it did for one in a loop, and so are
   the types, as statics casts a list of another alias. */
let adds_test = () => {
  let nodes = (~n, ~rounds, (elem, less, value)) => {
    let src =
      Printf.sprintf(
        {|type T = + Leaf + Node(T, T) in type S = + A(Int) + N in
type B = + B([%s]) in
let xs : [%s] = [%s] in
case B(xs) | B(xs) =>
let v : ? = %s in
let hidden : ? = xs in
%s0 end|},
        less,
        elem,
        String.concat(~sep=", ", List.init(n, ~f=_ => value)),
        value,
        String.concat(
          List.init(rounds, ~f=_ =>
            "let _ = (v :: xs, [v] @ xs, xs @ [v], (hidden : ["
            ++ less
            ++ "])) in\n"
          ),
        ),
      );
    let exp = AtOnce.exp(src);
    let (info_map, _) = StandaloneProgram.statics_and_elab(exp);
    check(list(string), src, [], Haz3lcore.ErrorPrint.all(info_map));
    let (result, _, _, nodes) = work_and_nodes(exp);
    check(dhexp_typ, src, AtOnce.exp("0"), result);
    nodes;
  };
  List.iter(
    [
      ("Int", "Int", "1"),
      ("Int", "?", "1"),
      ("(Int, Int)", "(Int, ?)", "(1, 2)"),
      ("(a=Int, b=Int)", "(a=Int, b=?)", "(a=1, b=2)"),
      ("([Int], Int)", "([Int], ?)", "([1], 2)"),
      ("Int -> Int", "Int -> ?", "fun x -> x"),
      ("Int -> Int", "? -> Int", "fun x -> 1"),
      ("(+ A(Int) + N)", "(+ A(?) + N)", "A(1)"),
      ("(T, Int)", "(T, ?)", "(Node(Leaf, Leaf), 1)"),
    ],
    ~f=((elem, less, _) as kind) => {
      let of_rounds = n =>
        nodes(~n, ~rounds=6, kind) - nodes(~n, ~rounds=3, kind);
      /* What is remembered of the types is built once, for the first list. */
      ignore(of_rounds(1));
      check(
        int,
        Printf.sprintf("a list of %s as one of %s", elem, less),
        of_rounds(5),
        of_rounds(25),
      );
    },
  );
};

/* A call casts an argument only if it does not have its parameter's type. The
   cast of the others is work that no result shows: a tuple cast as a whole, for
   one entry of an unknown type, also cast the function below to `? -> ?`, and
   with that the argument and the result of each call of it. Now `xs` alone is
   cast, which takes as long however many elements it has. */
let needless_casts_test = () => {
  let steps = (~ty, ~n) => {
    let (_, _, steps) =
      work(
        parse_exp(
          Printf.sprintf(
            "let xs : %s = [%s] in map(xs, fun n : Int -> n + 1)",
            ty,
            String.concat(~sep=", ", List.init(n, ~f=Int.to_string)),
          ),
        ),
      );
    steps;
  };
  let steps_of_cast = n => steps(~ty="?", ~n) - steps(~ty="[Int]", ~n);
  check(
    int,
    "the cast of a list of 20 takes the steps of that of a list of 2",
    steps_of_cast(2),
    steps_of_cast(20),
  );
};

/* Nothing casts what a builtin written in Hazel is given and gives. When it was
   cast as a whole to the type it declares, each call took steps for the casts of
   its argument and its result: 104 here, and 6 to 8 % of all in programs of
   tables, which call builtins on small lists. */
let builtin_casts_test = () => {
  let (_, _, steps) = work(parse_exp("length([])"));
  /* 87 on 2026-12-24 */
  within_budget("steps: a call of a builtin", ~budget=95, steps);
};

/* A tuple in a list is cast only where an entry has another type than the list
   says. Cast as a whole for its second entry, the first, a function of the type
   already, was cast along with it. */
let element_casts_test = () => {
  let steps = (~first, ~elem) => {
    let (_, _, steps) =
      work(
        AtOnce.exp(
          Printf.sprintf(
            {|let f = fun n : Int -> n in let u : ? = 1 in
let xs : [(%s, Int)] = %s in 0|},
            first,
            elem,
          ),
        ),
      );
    steps;
  };
  let cast = (~first, x) =>
    steps(~first, ~elem=Printf.sprintf("[(%s, u)]", x))
    - steps(~first, ~elem=Printf.sprintf("[(%s, 1)]", x));
  check(
    int,
    "a function beside what is cast takes no more than a number",
    cast(~first="Int", "2"),
    cast(~first="Int -> Int", "f"),
  );
};

/* The performance report's work counter (bench/perf_work.re) counts under
   a step limit, in one evaluation: the count must be the one the budgets
   see, and a program over the limit must stop rather than hang. */
let limited_test = () => {
  let exp = parse_exp(program(~rounds=1, ~fib=5));
  let (_, _, steps) = work(exp);
  let (elab, eval_info) = StandaloneProgram.prepare(exp);
  let limited = step_limit =>
    Evaluator.evaluate_counting_work_limited(
      ~step_limit,
      ~eval_info,
      ~env=Builtins.env_init,
      elab,
    )
    |> Option.map(~f=snd);
  check(
    option(int),
    "under a generous limit: the same count",
    Some(steps),
    limited(steps * 2),
  );
  check(option(int), "over the limit: none", None, limited(steps / 2));
};

/* The node budgets above count what FreshGrammar builds (a few hundred of
   their nodes), too few to fail them if that count went missing: check it
   exactly. One node per constructor, whether the annotation is the default
   (a fresh id) or given, as Grammar.Factory asks for the default either
   way. */
let fresh_grammar_test = () => {
  let delta = (build: unit => _): int => {
    let before = IdTagged.built^;
    ignore(build());
    IdTagged.built^ - before;
  };
  let ann = IdTagged.IdTag.fresh();
  check(
    int,
    "an expression, default annotation",
    1,
    delta(() => IdTagged.FreshGrammar.Exp.int(1)),
  );
  check(
    int,
    "an expression, given annotation",
    1,
    delta(() => IdTagged.FreshGrammar.Exp.int(~ann, 1)),
  );
  check(
    int,
    "a type, default annotation",
    1,
    delta(() => IdTagged.FreshGrammar.Typ.bool()),
  );
  check(
    int,
    "a type, given annotation",
    1,
    delta(() => IdTagged.FreshGrammar.Typ.bool(~ann, ())),
  );
  check(
    int,
    "an ascription and its type, defaults",
    3,
    delta(() =>
      IdTagged.FreshGrammar.Exp.asc(
        IdTagged.FreshGrammar.Exp.bool(true),
        IdTagged.FreshGrammar.Typ.bool(),
      )
    ),
  );
};

/* What the editor does for one key, as a cell does it: the action, then what
   is recalculated. The nodes built by a caret move, or by a key while statics
   waits (StaticsDebounce), do not grow with the program: comparing the
   elaborated program with itself built it twice (10 nodes a binding here),
   which is work at every key for nothing. */
let key_nodes_test = () => {
  let base = Web.Settings.Model.init;
  List.iter(
    [false, true],
    ~f=probe_all => {
      let settings = {
        ...base,
        core: {
          ...base.core,
          probe_all,
        },
      };
      let calculate = (~is_edited, ~statics_mode=Web.StaticsMode.Normal, cell) =>
        Web.CellEditor.Update.calculate(
          ~settings=settings.core,
          ~is_edited,
          ~statics_mode,
          ~queue_worker=None,
          ~stitch=Fun.id,
          cell,
        );
      let perform = (a: Haz3lcore.Action.t, cell) =>
        Web.CellEditor.Update.update(
          ~settings,
          ~mode=Editable,
          MainEditor(Perform(a)),
          cell,
        ).
          model;
      let move = perform(Move(Local(Left, ByChar)));
      List.iter(
        [100, 400],
        ~f=n => {
          /* loaded, the caret at its end, and moved once, which dismisses the
             completion offered there */
          let cell =
            EditorWork.zipper_of(EditorWork.let_chain(n))
            |> Haz3lcore.Editor.Model.mk(~root=Exp)
            |> Web.CellEditor.Model.mk
            |> calculate(~is_edited=true)
            |> move
            |> calculate(~is_edited=false);
          let measure = (what, f) => {
            let before = IdTagged.built^;
            let after: Web.CellEditor.Model.t = f(cell);
            let name =
              Printf.sprintf(
                "%s, %d bindings%s",
                what,
                n,
                probe_all ? ", probe_all" : "",
              );
            within_budget(
              "nodes: " ++ name,
              ~what=Nodes,
              ~budget=0,
              IdTagged.built^ - before,
            );
            /* statics builds its casts uncounted, so ask for this too */
            check(
              bool,
              name ++ ": statics not run again",
              true,
              phys_equal(
                cell.editor.statics.info_map,
                after.editor.statics.info_map,
              ),
            );
            /* The result is still displayed while a new evaluation waits.
               Editing the source cannot have edited that read-only cell. */
            let result_statics = (cell: Web.CellEditor.Model.t) =>
              switch (cell.result.display) {
              | Evaluation(Calculated(Some((_, editor)))) => editor.statics
              | Evaluation(Pending | Calculated(None))
              | Stepper(_) => fail("expected a displayed result")
              };
            check(
              bool,
              name ++ ": retained result not checked again",
              true,
              phys_equal(result_statics(cell), result_statics(after)),
            );
            /* under probe_all, as many as the program has terms */
            check(
              bool,
              name ++ ": probe targets not computed again",
              true,
              phys_equal(
                cell.editor.statics.targets,
                after.editor.statics.targets,
              ),
            );
          };
          measure("caret move", cell =>
            calculate(~is_edited=false, move(cell))
          );
          measure("deferred key", cell =>
            calculate(
              ~is_edited=true,
              ~statics_mode=Defer,
              perform(Insert("1"), cell),
            )
          );
        },
      );
    },
  );
};

/* What `actions` add to the counter, in `before ++ after` with the caret between
   the two. */
let counted = (counter: ref(int), ~before, ~after, actions): int => {
  open Haz3lcore;
  let syntax = CachedSyntax.init(~root=Exp, Zipper.init());
  let perform = (z: Zipper.t, a: Action.t): Zipper.t =>
    switch (
      Perform.go(
        ~settings=CoreSettings.on,
        ~statics=CachedStatics.empty,
        ~syntax,
        ~root=Exp,
        a,
        {
          zipper: z,
          col_target: None,
        },
      )
    ) {
    | Ok(z) => z
    | Error(_) => failwith("counted: an action failed")
    };
  let z =
    List.init(String.length(after), ~f=_ =>
      Action.Move(Local(Left, ByChar))
    )
    |> List.fold(
         ~init=perform(Zipper.init(), Paste(before ++ after)),
         ~f=perform,
       );
  let count = counter^;
  let _: Zipper.t = List.fold(actions, ~init=z, ~f=perform);
  counter^ - count;
};
let tiles_remolded = counted(Haz3lcore.Segment.tiles_remolded);

let typed = (text): list(Haz3lcore.Action.t) =>
  List.map(String.to_list(text), ~f=c =>
    Haz3lcore.Action.Insert(String.make(1, c))
  );

/* `n` parts, numbered. */
let parts = (~sep, n, part) =>
  String.concat(~sep, List.init(n, ~f=i => part(string_of_int(i))));

/* An edit remolds what it may have changed, not a branch it did not touch
   (2888/F22): the tiles remolded while typing in an unfinished form must be as
   few whatever the size of the form around it. */
let typing_test = () => {
  let remolded = n =>
    tiles_remolded(
      ~before="if (let y = 1",
      ~after=") then " ++ parts(~sep=" + ", n, i => "x" ++ i) ++ " else 0",
      typed(String.make(40, '1')),
    );
  let small = remolded(20);
  /* 40 on 2026-12-23: one for each character. */
  within_budget("typing, small branch", ~what=Tiles, ~budget=44, small);
  check(int, "typing, large branch: the same", small, remolded(320));
};

/* A caret that moves changes nothing, and remolds nothing (2888/F33), also
   where it takes the form it leaves or enters apart. */
let moving_test = () => {
  let items = parts(~sep="; ", 20, i => "x" ++ i);
  let moves = (~n=1, d) =>
    List.init(n, ~f=_ => Haz3lcore.Action.Move(Local(d, ByChar)));
  let none = (name, ~before, ~after, actions) =>
    check(int, name, 0, tiles_remolded(~before, ~after, actions));
  none("over the end", ~before="{" ++ items, ~after="}", moves(Right));
  none(
    "back over the end",
    ~before="{" ++ items ++ "}",
    ~after="",
    moves(Left),
  );
  none(
    "over the start",
    ~before="",
    ~after="{" ++ items ++ "}",
    moves(Right),
  );
  none("back over it", ~before="{", ~after=items ++ "}", moves(Left));
  none(
    "over a delimiter",
    ~before="if " ++ items,
    ~after=" then 1 else 2",
    moves(~n=6, Right),
  );
  none(
    "selecting",
    ~before="{" ++ items,
    ~after="}",
    [Select(Resize(Local(Right, ByChar)))],
  );
};

/* A form that is put together settles what is newly enclosed in it, and what
   gets another sort, not what it had already or what is before it
   (2888/F34). */
let closing_test = () => {
  let remolded = (~before, ~after="", keys, n) =>
    tiles_remolded(~before=before(n), ~after, typed(keys));
  let in_budget = (name, ~budget, count) => {
    let small = count(20);
    within_budget(name ++ ", small", ~what=Tiles, ~budget, small);
    check(int, name ++ ", large: the same", small, count(320));
  };
  /* 8 on 2026-12-23: two for a letter, and `1` in its new place */
  in_budget(
    "completing an if",
    ~budget=8,
    remolded(
      ~before=n => "if " ++ parts(~sep=" + ", n, i => "x" ++ i) ++ " then 1 ",
      "else",
    ),
  );
  let lets = n => parts(~sep=" ", n, i => "let x" ++ i ++ " = 0 in") ++ " ";
  /* 3 on 2026-12-23: the parens and what is in them */
  in_budget(
    "parens after definitions, opened last",
    ~budget=3,
    remolded(~before=lets, ~after="1)", "("),
  );
  in_budget(
    "parens after definitions, closed",
    ~budget=3,
    remolded(~before=n => lets(n) ++ "(1", ")"),
  );
  /* 3 on 2026-12-23. A derivation's expressions are one run (2888/F40). */
  in_budget(
    "parens in a derivation, opened last",
    ~budget=3,
    remolded(
      ~before=
        n => "of_alfa_exp " ++ parts(~sep=" + ", n, i => "x" ++ i) ++ " + ",
      ~after="1) end",
      "(",
    ),
  );
  /* What stands before a selection is known where it was (2888/F45). */
  let wrapped = (~before, n) =>
    tiles_remolded(
      ~before=before(n) ++ "1",
      ~after="",
      [Select(Resize(Local(Left, ByChar))), Insert("(")],
    );
  in_budget("wrapping after definitions", ~budget=3, wrapped(~before=lets));
  in_budget(
    "wrapping the last operand",
    ~budget=3,
    wrapped(~before=n => parts(~sep=" + ", n, i => "x" ++ i) ++ " + "),
  );
};

/* A key looks for what each unfinished form waits for, but not through all that
   follows it, nor through all forms that wait: that is the square of
   their number, for each key. */
let searching_test = () =>
  List.iter([20, 80, 320], ~f=n =>
    within_budget(
      Printf.sprintf("typing after %d unfinished definitions", n),
      ~what=Searched,
      ~budget=n,
      counted(
        Haz3lcore.Segment.pieces_searched,
        ~before=parts(~sep=" ", n, i => "let x" ++ i ++ " = 0"),
        ~after="",
        typed("1"),
      ),
    )
  );

/* What a paste remolds is linear in its size, also where it is typed key by key
   (2888/F57). `budget` is the tiles for so many lines; 320 lines only where Menhir
   reads them, as typing takes seconds. */
let pasted = (name, ~sizes=[20, 80], ~budget, text) =>
  test_case(name, `Quick, () =>
    List.iter(sizes, ~f=n =>
      within_budget(
        Printf.sprintf("%s, %d lines", name, n),
        ~what=Tiles,
        ~budget=budget(n),
        tiles_remolded(~before="", ~after="", [Paste(text(n))]),
      )
    )
  );
let pasted_tests = {
  let modl = (first, n) =>
    "{ "
    ++ first
    ++ "; "
    ++ parts(~sep="; ", n, i => "let x" ++ i ++ " = 0")
    ++ " }";
  let lets = n => parts(~sep=" ", n, i => "let x" ++ i ++ " = 0 in");
  [
    pasted(
      "a sum in a module",
      ~sizes=[20, 80, 320],
      ~budget=n => 6 * n,
      modl("let a = (1 : A + B)"),
    ),
    /* The quote ends the string, and the next opens another, which has all the
       rest in it and is read at once. */
    pasted(
      "an escaped quote in a module",
      ~budget=_ => 34,
      modl({|let s = "a\"b"|}),
    ),
    pasted(
      "a derivation in a module",
      ~budget=n => 30 * n,
      modl("let d = of_alfa_exp 1 + 2 end"),
    ),
    pasted(
      "a derivation of definitions",
      ~budget=n => 21 * n,
      n => "of_alfa_exp " ++ lets(n) ++ " 1 end",
    ),
    pasted(
      "an abstract type in a signature",
      ~budget=n => 47 * n,
      n =>
        "type S = { type t; "
        ++ parts(~sep="; ", n, i => "let x" ++ i ++ " : Int")
        ++ " } in 0",
    ),
    /* The editor writes the linebreak as the two characters. */
    pasted(
      "a parenthesis in a string of two lines",
      ~budget=n => 5 * n,
      n => "let s = \"hello (\\nworld\" in " ++ lets(n) ++ " s",
    ),
    /* A real one breaks the string, so it is as with the escaped quote. */
    pasted(
      "a string broken by a linebreak",
      ~budget=_ => 56,
      n => "let s = \"hello (\nworld\" in " ++ lets(n) ++ " s",
    ),
  ];
};

/* A probe's drawer after each of 200 runs of a program, with a closure in the
   value: the first is laid out, and the others are known by it, which builds
   no node. */
let drawer_test = () => {
  let value = () =>
    switch (
      Test_DynamicTypInfer.first_probe_samples_and_ctx(
        "let k = 1 in ^^probe((data = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10], f = fun x -> x + k))",
      )
    ) {
    | ([s, ..._], _) => s.value
    | ([], _) => fail("no samples")
    };
  let nodes = ref(0);
  for (_ in 1 to 200) {
    let value = value();
    let before = IdTagged.built^;
    let _: Haz3lcore.ValueOutline.out =
      Haz3lcore.(
        ValueOutline.layout(
          ProjectorInfo.utility_shown,
          value,
          ~width=80,
          ~rows=15,
          ~folds=ValueOutline.no_folds,
        )
      );
    nodes := nodes^ + IdTagged.built^ - before;
  };
  within_budget("drawer, 200 runs", ~what=Nodes, ~budget=123, nodes^);
};

let change_number = (~root, name, n, seg) => {
  open Haz3lcore;
  let (edited, found) =
    CorpusUtil.edit_token(
      ~keep_id=true,
      ~needle=EditorWork.literal(n / 2),
      ~repl="77777",
      seg,
    );
  check(bool, name ++ " edit", true, found);
  let before = MakeTerm.program(~root, seg);
  (before, edited);
};

let count_retained =
    (before: Haz3lcore.MakeTerm.t, after: Haz3lcore.MakeTerm.t) =>
  Id.Map.fold(after.terms, ~init=0, ~f=(~key, ~data, count) =>
    Option.exists(Id.Map.find(before.terms, key), ~f=phys_equal(data))
      ? count + 1 : count
  );

/* One local binding can own a table. The rows must still be separate
   contributions to the program maps. */
let short_chain = locals => {
  open Haz3lcore;
  let n = 16;
  let table = EditorWork.definition(Rows, n);
  let source =
    "let f = fun x -> "
    ++ (locals == 2 ? "let y = x in " : "")
    ++ table
    ++ " in 1";
  let seg = CorpusUtil.seg_of(source);
  let (before, edited) = change_number(~root=Exp, "local table", n, seg);
  let after = MakeTerm.program(~root=Exp, ~previous=seg, edited);
  let retained = count_retained(before, after);
  Printf.printf("PERF %d locals: %d terms retained\n", locals, retained);
  check(bool, "unchanged local rows", true, retained >= 7 * (n - 1));
};

/* Rebuilding a single chunk can still mean redrawing the entire file.
   Count the lines actually measured and the retained operands too. */
let definition_test = (~root: Sort.t=Exp, shape) => {
  open Haz3lcore;
  let n = 64;

  let name = EditorWork.name(shape);
  let seg =
    CorpusUtil.seg_of(
      ~root,
      Sort.equal(root, Mod)
        ? EditorWork.member_function(n) : EditorWork.definition(shape, n),
    );
  let (before, edited) = change_number(~root, name, n, seg);
  let added = MakeTerm.Incr.terms_added^;
  let kept = MakeTerm.Incr.skels_kept^;
  let built = Segment.skels_built^;
  let after = MakeTerm.program(~root, ~previous=seg, edited);
  /* The row, the local item and its enclosing frames. Collecting
     comments on the member must not group any of them a second time. */
  let limit =
    switch (shape) {
    | EditorWork.Rows => Some(4)
    | LocalRows => Some(7)
    | MemberLocalRows => Some(13)
    | InlineLocalRows => Some(10)
    | MemberBindings => Some(8)
    | Bindings
    | BindingsToRules
    | Rules
    | Members
    | Elements
    | LocalRules
    | LocalElements => None
    };
  Option.iter(
    limit,
    ~f=max => {
      let count = Segment.skels_built^ - built;
      Printf.printf("PERF %s: %d skeletons built\n", name, count);
      check(bool, name ++ " groups each segment once", true, count <= max);
    },
  );
  check(
    int,
    name ++ " program and definition skeletons",
    switch (shape) {
    | EditorWork.MemberLocalRows => 5
    | InlineLocalRows => 4
    | MemberBindings
    | LocalRows
    | LocalElements
    | LocalRules => 3
    | Bindings
    | BindingsToRules
    | Elements
    | Rows
    | Rules
    | Members => 2
    },
    MakeTerm.Incr.skels_kept^ - kept,
  );
  if (Poly.equal(shape, EditorWork.Bindings)) {
    /* Each let on the path gets a new body. Its untouched pattern
       and value must already be in the union. */
    let written = MakeTerm.Incr.terms_added^ - added;
    Printf.printf("PERF %s: %d terms added\n", name, written);
    check(
      bool,
      name ++ " only the frame and changed item added",
      true,
      written <= n + 8,
    );
  };
  let retained = count_retained(before, after);
  Printf.printf("PERF %s: %d terms retained\n", name, retained);
  /* A list keeps its grouping and lines. Only a closed segment
     (a row or a pattern) or an item also keeps its terms. */
  let per_line =
    switch (shape) {
    | Members => 3
    | LocalElements
    | Elements => 0
    | MemberLocalRows
    | InlineLocalRows
    | LocalRows
    | Rows => 7
    | LocalRules
    | Rules => 1
    | MemberBindings
    | Bindings
    | BindingsToRules => 2
    };
  if (per_line > 0) {
    check(
      bool,
      name ++ " retained terms from untouched lines",
      true,
      retained >= per_line * (n - 1),
    );
  };
  let empty = Id.Map.empty;
  let old = Measured.program(~root, seg, empty, empty);
  let current =
    Measured.program(
      ~root,
      ~previous=(seg, empty, empty),
      edited,
      empty,
      empty,
    );
  let lines =
    Array.foldi(current.chunks, ~init=0, ~f=(i, lines, c) =>
      phys_equal(c.c_flat, old.chunks[i].c_flat) ? lines : lines + c.c_height
    );
  check(int, name ++ " lines remeasured", 1, lines);
};

let probe_test = () => {
  open Haz3lcore;
  module E = IdTagged.FreshGrammar.Exp;
  let display = (name, ~budget, width, value) => {
    let pieces = ref(0);
    let utility = ProjectorInfo.utility_shown;
    let meter = {
      ...utility,
      exp_to_seg: (~inline, x) => {
        let seg = utility.exp_to_seg(~inline, x);
        pieces := pieces^ + List.length(Segment.ids(seg));
        seg;
      },
    };
    ignore(ProbeUtil.abbreviated_seg_of(meter, width, value));
    within_budget(name, ~what=Printed, ~budget, pieces^);
  };
  let list = xs => E.list_lit(~ty=Typ.unsettled, xs);
  let rows =
    List.init(3, ~f=i =>
      E.tuple_entries([
        E.labeled("id", E.int(i)),
        E.labeled("name", E.string("Alexandria")),
      ])
    );
  display("three records", ~budget=29, 12, list(rows));
  /* The outer list is short enough to try whole. Neither inner list
     should reach the printer whole, even in a rejected candidate. */
  let big = () => list(List.init(20000, ~f=E.int));
  display("two large lists", ~budget=83, 20, list([big(), big()]));
};

/* After priming `let x = [0, 1, ..., n-1] in x`, moving the caret at the end
   (`in x|` -> `in |x`) leaves the entire list tile physically shared. MakeTerm
   must hit its caches without walking or deep-comparing the unchanged list,
   so call count does not grow between n = 50 (<1000 pieces) and n = 500
   (>1000 pieces). */
let caret_move_maketerm_test = () => {
  let calls_for = (n: int): int => {
    let text = "let x = " ++ EditorWork.items("[", "]", n) ++ " in x";
    let z = EditorWork.zipper_of(text);
    ignore(
      Haz3lcore.MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp),
    );
    ignore(Haz3lcore.MakeTerm.go(Haz3lcore.Zipper.unselect_and_zip(z)));
    let moved =
      Option.value_exn(Haz3lcore.Zipper.move(Util.Direction.Left, z));
    let seg = Haz3lcore.Zipper.unselect_and_zip(moved);
    let calls =
      EditorWork.function_calls(() => {
        ignore(
          Haz3lcore.MakeTerm.from_zip_for_sem_with_completion(
            moved,
            ~root=Exp,
          ),
        );
        ignore(Haz3lcore.MakeTerm.go(seg));
      });
    Printf.printf("PERF caret move MakeTerm (n=%d): %d calls\n", n, calls);
    calls;
  };
  let small = calls_for(50);
  let large = calls_for(500);
  check(
    bool,
    Printf.sprintf(
      "n=500 (%d calls) stays near n=50 (%d calls)",
      large,
      small,
    ),
    true,
    large <= small * 2,
  );
};

/* As in hazel_bench, give each pass fresh ids. After statics the
   syntax pass on a complete program should reuse the semantic parse.
   Count the passes separately so a saving in one cannot hide a second
   parse or print in another. */
let cold_editor_tests = {
  open Haz3lcore;
  open EditorWork;
  let budget = (name, ~budget, setup) =>
    test_case(
      name,
      `Quick,
      () => {
        let calls = function_calls(setup());
        within_budget(name, ~what=Calls, ~budget, calls);
      },
    );
  let program = () => fresh_copy(zipper_of(let_chain(100)));
  [
    budget(
      "Cold MakeTerm",
      ~budget=980000,
      () => {
        let z = program();
        () => ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
      },
    ),
    budget(
      "Cold syntax after statics",
      ~budget=255000,
      () => {
        let z = program();
        let st = statics(z);
        () => ignore(syntax(z, st));
      },
    ),
    budget(
      "Paste a list of 64 items",
      ~budget=323000,
      () => {
        let z = Zipper.init();
        let paste = [Action.Paste(items("[", "]", 64))];
        /* Prime Form's per-token tables even when this test runs alone.
           The measured paste builds a new program with fresh ids. */
        ignore(perform(Zipper.init(), paste));
        () => ignore(perform(z, paste));
      },
    ),
    /* Drawing the rows needs no reverse map. Keep the cost of the first
       arbitrary lookup in view even when a cold layout skips it. */
    budget(
      "First measured position by id",
      ~budget=245000,
      () => {
        let z = program();
        let s = syntax(z, statics(z));
        let id = Piece.id(List.hd_exn(s.segment));
        () => ignore(Option.value_exn(Measured.find_by_id(id, s.measured)));
      },
    ),
  ];
};

/* What the page walks to find which code still waits, while an evaluation of a
   chain of n definitions runs: over all batches of results, each part of the
   program once, when it is finished. Walking the rest of the chain again for
   each `let` that finished froze the page for seconds on 2,000 lines. */
let waiting_code_test = () =>
  List.iter(
    [100, 200],
    ~f=n => {
      let (_, batches, _) =
        Test_Evaluator_Incremental.eval_in_batches(
          ~step_budget=100,
          ~prev=IncrEval.empty,
          EditorWork.statics(EditorWork.zipper_of(EditorWork.let_chain(n))).
            term,
        );
      check(
        bool,
        Printf.sprintf("many batches for %d definitions", n),
        true,
        List.length(batches) >= n / 10,
      );
      let (walked, _) =
        List.fold(
          batches,
          ~init=(0, IncrEval.empty_outbox),
          ~f=((walked, seen), batch) => {
            let finished = seen.completed;
            let ids = IncrEval.visible_ids(~finished, batch.completed);
            (walked + List.length(ids), IncrEval.merge_outbox(batch, seen));
          },
        );
      within_budget(
        Printf.sprintf("waiting code: terms walked, %d definitions", n),
        ~what=Nodes,
        ~budget=n * 5,
        walked,
      );
    },
  );

let tests = (
  "PerfBudgets",
  List.map(EditorWork.definitions, ~f=shape =>
    test_case("One changed line in a " ++ EditorWork.name(shape), `Quick, () =>
      definition_test(shape)
    )
  )
  @ [
    test_case("One changed local definition at Mod", `Quick, () =>
      definition_test(~root=Mod, Bindings)
    ),
    test_case(
      "Tables in short chains",
      `Quick,
      () => {
        short_chain(1);
        short_chain(2);
      },
    ),
    test_case("Probe candidates stay small", `Quick, probe_test),
    test_case(
      "Typing in an unfinished form: tiles remolded within budget",
      `Quick,
      typing_test,
    ),
    test_case("Moving the caret: no tiles remolded", `Quick, moving_test),
    test_case(
      "Closing a form: tiles remolded within budget",
      `Quick,
      closing_test,
    ),
    test_case(
      "Typing after unfinished forms: pieces searched within budget",
      `Quick,
      searching_test,
    ),
    test_case("Cold run: steps within budget", `Quick, cold_test),
    test_case("Re-run after an edit: steps within budget", `Quick, edit_test),
    test_case("Cold run and re-run: nodes within budget", `Quick, nodes_test),
    test_case(
      "Reads of an annotated variable: nodes within budget",
      `Quick,
      annotated_reads_test,
    ),
    test_case(
      "Typed rows crossing a typed parameter: steps and nodes within budget",
      `Quick,
      typed_test,
    ),
    test_case(
      "Mutual recursion: steps and nodes within budget",
      `Quick,
      mutual_test,
    ),
    test_case(
      "An argument that grows from call to call: steps and nodes within budget",
      `Quick,
      growing_argument_test,
    ),
    test_case(
      "A constructor there and back: as many nodes for a long list",
      `Quick,
      there_and_back_test,
    ),
    test_case(
      "Adds to a list of each kind: as many nodes for a long one",
      `Quick,
      adds_test,
    ),
    test_case(
      "Casts that change nothing take no steps",
      `Quick,
      needless_casts_test,
    ),
    test_case(
      "A builtin written in Hazel casts nothing",
      `Quick,
      builtin_casts_test,
    ),
    test_case(
      "Of a tuple in a list, only what needs it is cast",
      `Quick,
      element_casts_test,
    ),
    test_case(
      "Caret move and deferred key: no nodes, no statics",
      `Quick,
      key_nodes_test,
    ),
    test_case(
      "Drawer of a value with a closure, 200 runs: nodes within budget",
      `Quick,
      drawer_test,
    ),
    test_case(
      "Caret move: MakeTerm stays O(1) on an unchanged large subtree",
      `Quick,
      caret_move_maketerm_test,
    ),
    test_case(
      "Waiting code: a batch walks only what it finished",
      `Quick,
      waiting_code_test,
    ),
    test_case(
      "Counting under a step limit: same count, or none",
      `Quick,
      limited_test,
    ),
    test_case(
      "FreshGrammar: one node per constructor, any annotation",
      `Quick,
      fresh_grammar_test,
    ),
  ]
  @ pasted_tests
  @ cold_editor_tests,
);
