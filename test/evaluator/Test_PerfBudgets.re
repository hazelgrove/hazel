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
  | Bytes
  | Tiles
  | Printed
  | Calls
  | Searched
  | Runs;

let within_budget =
    (name: string, ~what=Steps, ~budget: int, count: int): unit => {
  let what =
    switch (what) {
    | Steps => "steps"
    | Nodes => "nodes"
    | Bytes => "bytes"
    | Tiles => "tiles remolded"
    | Printed => "pieces printed"
    | Calls => "calls"
    | Searched => "pieces searched"
    | Runs => "touching runs"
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
  /* 96,444 on 2026-12-12; 64,122 with SetEnv (no Closure step per body). */
  within_budget("cold run", ~budget=70_600, steps);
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
  /* 132 with SetEnv (no Closure step per body). */
  within_budget("re-run after an edit", ~budget=150, steps);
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

/* The slider is unchanged. Even a variable called slider is independent
   of ^slider, so editing it must not force fib to run again. */
let livelit_edit_test = () => {
  let rerun = (name, body) => {
    let exp =
      parse_exp(
        {|let fib : Int -> Int =
            fun n -> if n < 2 then n else fib(n - 1) + fib(n - 2) in |}
        ++ body,
      );
    let (_, prev, _) = work(exp);
    check(
      bool,
      Printf.sprintf("cold run qualifies for reuse (%d steps)", prev.steps),
      true,
      prev.steps >= WorkerServer.incremental_min_prev_steps,
    );
    let edited = replace_int_lit(~from=777, ~to_=778, exp);
    let (result, _, steps) = work(~prev, edited);
    check(dhexp_typ, name, parse_exp("(2584, 778)"), result);
    within_budget(name, ~budget=91, steps);
  };
  rerun(
    "edit after a slider",
    "let l = ^slider(18) in let r = fib(l) in let knob = 777 in (r, knob)",
  );
  rerun(
    "edit a variable named slider",
    "let slider = 777 in let l = ^slider(18) in let r = fib(l) in (r, slider)",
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
   2026-12-25. When each read compared it, it was 19,529.
   Freshening the result also visits the cached constructor type once.
   Its arrow, sum and 40 constructor names add 42 nodes. Its payloads
   are shared with the list type and add none. */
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
    ~budget=431,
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
  /* 49,589 with SetEnv (no Closure step per body). */
  within_budget("typed rows", ~budget=54_600, steps);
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
let mutual_test = () => {
  let work = (~binder=?, ()) => {
    let (result, _, steps, nodes) =
      work_and_nodes(parse_exp(Programs.mutual_recursion(~binder?, 200)));
    check(dhexp_typ, "the program's value", parse_exp("true"), result);
    (steps, nodes);
  };
  let (steps, nodes) = work();
  /* 27,349 steps and 4,225 nodes on 2026-12-25 (as in the cold run); with the
     binder's type on the projecting pattern too, twice the nodes */
  /* 18,298 steps with SetEnv (no Closure step per body). */
  within_budget("mutual recursion", ~budget=20_200, steps);
  within_budget("nodes: mutual recursion", ~what=Nodes, ~budget=4_650, nodes);
  /* 2892/F17: with the types at one depth, the projecting pattern need
     not cast the functions again. With that cast it was 9,043 nodes. */
  List.iter(
    [
      "(e, o) : (Int -> Bool, Int -> Bool)",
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
  /* With one function left at ?, even the flat binder incurs casts. */
  let (_, flat) = work(~binder="(e : Int -> Bool, o : ?)", ());
  let (_, nested) = work(~binder="((e : Int -> Bool), o) : (?, ?)", ());
  /* The name is unpacked from the type of the whole by its own at each call, as
     by a let: 7,846 vs 7,042, where 7,246 was with both types in the body. */
  within_budget(
    "nodes: mutual recursion, a type inside another",
    ~what=Nodes,
    ~budget=flat * 12 / 10,
    nested,
  );
  /* The functions are checked against the outer ?s, and each call casts the
     one that it takes from the fixpoint to its inner type. Count the extra nodes
     over the same functions checked against those types directly (9,653 vs
     4,243; 8,452 where each unrolling cast both). */
  let (_, flat) = work(~binder="(e : Int -> Bool, o : Int -> Bool)", ());
  let (_, nested) =
    work(~binder="((e : Int -> Bool), (o : Int -> Bool)) : (?, ?)", ());
  within_budget(
    "nodes: mutual recursion, both functions annotated",
    ~what=Nodes,
    ~budget=nodes * 11 / 10,
    flat,
  );
  within_budget(
    "extra nodes: both functions inside (?, ?)",
    ~what=Nodes,
    ~budget=5_900,
    nested - flat,
  );
};

/* The same cost without a tuple to unpack: each call casts the fixpoint to the
   inner type by a `let`. Waiting for the condition before casting the chosen
   branch reduced the extra nodes from 3,602 to 2,804. */
let single_recursion_test = () => {
  let work = binder => {
    let program =
      Printf.sprintf(
        "let %s = fun n -> if n == 0 then 0 else f(n - 1) in f(200)",
        binder,
      );
    let (result, _, steps, nodes) = work_and_nodes(parse_exp(program));
    check(dhexp_typ, binder, parse_exp("0"), result);
    (steps, nodes);
  };
  let (_, flat) = work("f : Int -> Int");
  let (steps, nested) = work("(f : Int -> Int) : ?");
  within_budget("nodes: single recursion", ~what=Nodes, ~budget=2_900, flat);
  within_budget(
    "extra nodes: one function inside ?",
    ~what=Nodes,
    ~budget=3_100,
    nested - flat,
  );
  /* 16,678 steps with SetEnv (no Closure step per body). */
  within_budget("single recursion, inside ?", ~budget=18_400, steps);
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
  /* 203,505 steps and 32,868 nodes on 2026-12-25; 141,790 steps with SetEnv. */
  within_budget("a growing argument", ~budget=156_000, steps);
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
  /* 87 on 2026-12-24, 64 without a trampoline bind, 37 with SetEnv. */
  within_budget("steps: a call of a builtin", ~budget=41, steps);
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

let perform = {
  let syntax = lazy(Haz3lcore.CachedSyntax.init(Haz3lcore.Zipper.init()));
  (z: Haz3lcore.Zipper.t, a: Haz3lcore.Action.t) =>
    switch (
      Test_Editing.perform_one(
        ~settings=CoreSettings.on,
        ~statics=Haz3lcore.CachedStatics.empty,
        ~syntax=Lazy.force(syntax),
        a,
        z,
      )
    ) {
    | Ok(z) => z
    | Error(_) => failwith("perform: an action failed")
    };
};

/* What `actions` add to the counter in `z`. */
let counted_in = (counter: ref(int), z: Haz3lcore.Zipper.t, actions): int => {
  let count = counter^;
  let _: Haz3lcore.Zipper.t = List.fold(actions, ~init=z, ~f=perform);
  counter^ - count;
};

/* What `actions` add to the counter, in `before ++ after` with the caret between
   the two. */
let counted = (counter: ref(int), ~before, ~after, actions): int => {
  let z =
    List.init(String.length(after), ~f=_ =>
      Haz3lcore.Action.Move(Local(Left, ByChar))
    )
    |> List.fold(
         ~init=perform(Haz3lcore.Zipper.init(), Paste(before ++ after)),
         ~f=perform,
       );
  counted_in(counter, z, actions);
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

/* The caret on the `d` side of the first token `word` of the program */
let beside = (d, word: string, z: Haz3lcore.Zipper.t): Haz3lcore.Zipper.t => {
  open Haz3lcore;
  let rec find = (seg: Segment.t) =>
    List.find_map(
      seg,
      ~f=
        fun
        | Piece.Tile({ form: Tok(token), id, _ })
            when String.equal(token, word) =>
          Some(id)
        | Tile(t) => List.find_map(t.children, ~f=find)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None,
    );
  let id = Option.value_exn(find(Zipper.unselect_and_zip(z)));
  Option.value_exn(Move.jump_to_side_of_id(d, z, id));
};

/* A letter or digit in a word of the same kind between whitespace,
   separators or enclosing brackets can skip the reading.
   For other keys read every token once and check the settled sorts
   when the reading succeeds. If it fails, the editor can still check
   whether the original was a program. */
let middle_key_test = () => {
  let lines = n =>
    parts(~sep="\n", n, i => "let x" ++ i ++ " = f(1, (2 + 3)) in") ++ "\n";
  let finished =
    perform(
      Haz3lcore.Zipper.init(),
      Paste(
        lines(450) ++ "let abc = f(6, ( 7 + 8)) in\n" ++ lines(449) ++ "zz",
      ),
    );
  let unfinished =
    List.fold(typed("("), ~init=beside(Left, "zz", finished), ~f=perform);
  let delete: Haz3lcore.Action.t = Destruct(Local(Right, ByChar));
  /* Without parentheses, every other member is a sibling of the
     number. A digit must not take those siblings apart. */
  let at_number = brackets => {
    let (number, code) =
      EditorWork.drawing_program(~brackets, "module", 100);
    beside(Right, number, perform(Haz3lcore.Zipper.init(), Paste(code)));
  };
  let bare = at_number(false);
  within_budget(
    "a digit beside a semicolon in 100 module lines",
    ~what=Calls,
    ~budget=73000,
    EditorWork.function_calls(() => ignore(perform(bare, Insert("1")))),
  );
  /* Opening the rest of the module may touch every following let.
     Count the prefix up to the first change and look for later shards
     once, however many of those members need a new opener. */
  let before = at_number(true);
  let after = perform(before, Move(Local(Right, ByChar)));
  let remove = (key, z, action) =>
    within_budget(
      key ++ " over a closing bracket before 47 more members",
      ~what=Searched,
      ~budget=2200,
      counted_in(Haz3lcore.Segment.pieces_searched, z, [action]),
    );
  remove("Delete", before, delete);
  remove("Backspace", after, Destruct(Local(Left, ByChar)));
  within_budget(
    "Enter between a number and its closing bracket",
    ~what=Searched,
    ~budget=0,
    counted_in(Haz3lcore.Segment.pieces_searched, before, typed("\n")),
  );
  /* The new brackets temporarily change every later member.
     Closing them must not rescan the program for each recovered '='. */
  within_budget(
    "pasting inside a bracket before 47 more members",
    ~what=Searched,
    ~budget=4500,
    counted_in(
      Haz3lcore.Segment.pieces_searched,
      before,
      [Paste(" + (2 * 3)")],
    ),
  );
  /* The new opener can take the old closer. Count the repair too,
     including its checks for crossing forms and preserved ids. */
  within_budget(
    "opening a bracket before the old closer in 100 module lines",
    ~what=Calls,
    ~budget=780000,
    EditorWork.function_calls(() => ignore(perform(before, Insert("(")))),
  );
  /* Three runs per line: f(1, and (2 and 3)). An edit that completes
     a form visits each of them once, including unchanged ones. */
  within_budget(
    "closing a delimiter in 900 definitions",
    ~what=Runs,
    ~budget=2970,
    counted_in(
      Haz3lcore.Reassociate.runs_cut,
      perform(beside(Right, "8", finished), delete),
      typed(")"),
    ),
  );
  List.iter(
    [
      ("a letter", 0, Util.Direction.Right, "abc", [], typed("d")),
      ("a digit", 0, Right, "7", [], typed("5")),
      ("a digit beside a comma", 0, Right, "6", [], typed("5")),
      ("pasting digits beside a comma", 0, Right, "6", [], [Paste("123")]),
      ("a space", 0, Right, "6", [], typed(" ")),
      ("an operator", 23800, Right, "6", [], typed("+")),
      /* The `in` that loses its opener looks back once: 13 steps, and one
         pass over the items for the closers that have an opener. That pass
         keeps many such searches from crossing the program each. */
      ("a delimiter deleted", 12920, Right, "8", [], [delete]),
      (
        "a delimiter typed, that finishes the item",
        23800,
        Right,
        "8",
        [delete],
        typed(")"),
      ),
      ("a delimiter typed, that does not", 12920, Left, "6", [], typed("(")),
    ],
    ~f=((name, budget, d, word, before, keys)) => {
      let count = z =>
        counted_in(
          Haz3lcore.Segment.pieces_searched,
          List.fold(before, ~init=beside(d, word, z), ~f=perform),
          keys,
        );
      within_budget(name, ~what=Searched, ~budget, count(finished));
      within_budget(
        name ++ ", with an unfinished form far away",
        ~what=Searched,
        ~budget,
        count(unfinished),
      );
    },
  );
};

/* The weave checks token boundaries on the way through. Settling the whole
   file just to check them would remold the children of every definition. */
let loading_test = () => {
  open Haz3lcore;
  let text = EditorWork.let_chain(500);
  let before = Segment.tiles_remolded^;
  let z =
    PersistentZipper.parse_text(~source="budget", ~root=Exp, text)
    |> Option.value_exn;
  let count = Segment.tiles_remolded^ - before;
  check(string, "loaded text", text, PersistentZipper.to_string(z));
  within_budget("loading 500 definitions", ~what=Tiles, ~budget=550, count);
};

/* Moving one bracket can open a whole module of definitions. They
   must not each cost another pass over the module. */
let moved_signature = () => {
  open Haz3lcore;
  let n = 80;
  let members = parts(~sep="; ", n, i => "let x" ++ i ++ " : Int");
  let z = perform(Zipper.init(), Paste("module:a{" ++ members ++ "}in"));
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let before = Segment.tiles_remolded^;
  ignore(CanonicalCompletion.for_make_term(seg));
  let after = Segment.tiles_remolded^;
  let offer = CanonicalCompletion.for_editor(seg);
  ignore(CanonicalCompletion.materialize_all(~sort=Exp, seg));
  let equals =
    List.sum(
      (module Int), offer.insertions, ~f=(i: CanonicalCompletion.insertion) =>
      List.count(i.delimiters, ~f=(d: CanonicalCompletion.delimiter_info) =>
        String.equal(d.text, "=")
      )
    );
  check(int, "the module and each member need an equals sign", n + 1, equals);
  check(
    int,
    "view and All reuse the plan",
    0,
    Segment.tiles_remolded^ - after,
  );
  within_budget("the members", ~what=Tiles, ~budget=100 * n, after - before);
};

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
        counted_in(
          Haz3lcore.Segment.tiles_remolded,
          Haz3lcore.Zipper.init(),
          [Paste(text(n))],
        ),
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
      /* 146 tiles for 20 lines and 566 for 80, plus 2% rounded up. */
      ~budget=n => (102 * (7 * n + 6) + 99) / 100,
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
    /* So it does with a real one, and the string stays one (2cf2fc1f97). */
    pasted(
      "a string over two lines",
      ~budget=n => 5 * n,
      n => "let s = \"hello (\nworld\" in " ++ lets(n) ++ " s",
    ),
  ];
};

let probe_test = () => {
  open Haz3lcore;
  module E = IdTagged.FreshGrammar.Exp;
  let display = (name, ~budget, ~nodes=?, width, value) => {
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
    let built = IdTagged.built^;
    ignore(ProbeUtil.abbreviated_seg_of(meter, width, value));
    within_budget(name, ~what=Printed, ~budget, pieces^);
    Option.iter(nodes, ~f=budget =>
      within_budget(name, ~what=Nodes, ~budget, IdTagged.built^ - built)
    );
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
  /* A short list of options costs what a long one does. */
  let some = x => E.ap(Forward, E.constructor("Some", None), x);
  let none = E.constructor("None", None);
  let options = list([some(E.int(1)), none, some(E.int(3)), none]);
  display("four options in 12 columns", ~budget=49, 12, options);
  display("four options in 20 columns", ~budget=32, 20, options);
  /* The outer list is short enough to try whole. Neither inner list
     should reach the printer whole, even in a rejected candidate, or be
     walked: the nodes count the walk (`guard` in Abbreviate.re). */
  let big = () => list(List.init(20000, ~f=E.int));
  display(
    "two large lists",
    ~budget=29,
    ~nodes=220,
    20,
    list([big(), big()]),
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
  let nested = (~inside=Fn.id, name, kind, operand, budget) =>
    test_case(
      "Print nested " ++ name,
      `Quick,
      () => {
        let (module P) = ProjectorInit.to_module(kind);
        let model = Option.value_exn(P.init(Exp(operand())));
        let rec nest = (n, e) =>
          n <= 0
            ? e
            : nest(
                n - 1,
                Exp.fresh(
                  Projector(
                    {
                      kind,
                      model,
                    },
                    inside(e),
                  ),
                ),
              );
        let calls_for = n => {
          let term = nest(n, operand());
          let printed = ref([]);
          let calls =
            function_calls(() =>
              printed := QCheck_Util.editable_segment(term)
            );
          check(
            int,
            "all layers retained",
            n,
            List.length(MakeTerm.go(printed^).projector_list),
          );
          calls;
        };
        let c32 = calls_for(32);
        let c64 = calls_for(64);
        let c128 = calls_for(128);
        Printf.printf(
          "PERF Print nested %s: n=32:%d n=64:%d n=128:%d\n",
          name,
          c32,
          c64,
          c128,
        );
        /* Each previously reparsed every layer, costing over five million
           calls at depth 128. A livelit in another's model still has one
           application to check at each layer (684,195 on 2027-01-01). */
        within_budget(
          "Print 128 nested " ++ name,
          ~what=Calls,
          ~budget,
          c128,
        );
        check(
          bool,
          Printf.sprintf(
            "nested %s scale linearly: 32 (%d), 64 (%d), 128 (%d)",
            name,
            c32,
            c64,
            c128,
          ),
          true,
          c64 <= c32 * 3 && c128 <= c64 * 3,
        );
      },
    );
  let program = () => fresh_copy(zipper_of(let_chain(100)));
  [
    budget(
      "Cold MakeTerm",
      ~budget=658000,
      () => {
        let z = program();
        () => ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
      },
    ),
    budget(
      "Cold syntax after statics",
      ~budget=251500,
      () => {
        let z = program();
        let st = statics(z);
        () => ignore(syntax(z, st));
      },
    ),
    budget(
      "Print one probe in a sequence of 100 tests",
      ~budget=145000,
      () => {
        let text =
          "^^probe(0); " ++ parts(~sep="; ", 100, _ => "test true end");
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        let seg = Zipper.unselect_and_zip(z);
        let pins = z.refractors.manuals;
        check(int, "one probe", 1, List.length(pins));
        let print = () => Printer.of_segment(~refractors=pins, seg);
        check(string, "the probe stays in place", text, print());
        () => ignore(print());
      },
    ),
    budget(
      "Paste a list of 64 items",
      ~budget=363000,
      () => {
        let z = Zipper.init();
        let paste = [Action.Paste(items("[", "]", 64))];
        /* Prime Form's per-token tables even when this test runs alone.
           The measured paste builds a new program with fresh ids. */
        ignore(perform(Zipper.init(), paste));
        () => ignore(perform(z, paste));
      },
    ),
    nested("folds", Fold, () => IdTagged.FreshGrammar.Exp.int(1), 85_000),
    nested(
      "livelits",
      Livelit,
      () => Option.value_exn(Parser.to_term("^slider(3)", ~root=Exp)),
      90_000,
    ),
    nested(
      "livelit models",
      Livelit,
      () => Option.value_exn(Parser.to_term("^slider(3)", ~root=Exp)),
      ~inside=
        model =>
          Exp.fresh(Ap(Forward, Exp.fresh(LivelitName("slider")), model)),
      790_000,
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

/* How many function calls RUN makes in this bundle, leaving out Node and its
   GC. js_of_ocaml stubs Gc.counters, but V8 precise coverage counts calls even
   for hot functions. Local Inspector commands complete synchronously. */
let function_calls = (run: unit => unit): int => {
  open Js_of_ocaml;
  let count =
    Js.Unsafe.pure_js_expr(
      {|(function(run) {
    const session = new (require("node:inspector").Session)();
    session.connect();
    function post(method, params) {
      let response;
      session.post("Profiler." + method, params || {}, function(error, data) {
        response = {error, data};
      });
      if (!response || response.error) throw new Error("Inspector failed: " + method);
      return response.data;
    }
    try {
      post("enable");
      post("startPreciseCoverage", {callCount:true, detailed:false});
      run();
      const scripts = post("takePreciseCoverage").result;
      post("stopPreciseCoverage");
      const file = require("node:fs").realpathSync(__filename);
      const url = require("node:url").pathToFileURL(file).href;
      const bundle = scripts.find(s => s.url === url);
      return bundle.functions.reduce((sum, f) => sum + f.ranges[0].count, 0);
    } finally {
      session.disconnect();
    }
  })|},
    );
  let calls: int =
    Js.Unsafe.fun_call(count, [|Js.Unsafe.inject(Js.wrap_callback(run))|]);
  if (calls <= 0) {
    failwith("Test_PerfBudgets: missing function call counts");
  };
  calls;
};

/* Keep ids shared between edits, but fresh between rounds. */
let edit_versions = (prefix, length) => {
  open Haz3lcore;
  let edit: list(Action.t) = [Destruct(Local(Left, ByChar)), Insert("1")];
  let apply_all = (z, actions) => List.fold(actions, ~init=z, ~f=perform);
  let program = EditorWork.zipper_of(EditorWork.let_chain(length));
  let edited = apply_all(program, edit);
  let twice = apply_all(edited, edit @ [Insert("2")]);
  let thrice = apply_all(twice, [Insert("3")]);
  round => {
    let n = ref(0);
    let make = () => {
      incr(n);
      Util.Id.mk_str(Printf.sprintf("%s%d/%d", prefix, round, n^));
    };
    let renaming = ref(Util.Id.Map.empty);
    List.map(
      [program, edited, twice, thrice],
      ~f=EditorWork.fresh_copy(~make, ~renaming),
    );
  };
};

/* The work of parsing a program after an edit, and again without one, is the
   same whichever other programs the memo tables hold, and repeat hits on the
   newest version do not slow down as earlier versions collect in the same
   bucket. Every round is the same program with other ids, edited
   three times: ids decide which programs share a bucket of a hash table, so a
   lookup that may compare the program with its old versions, or not, shows as
   rounds that differ or later repeat hits that grow. The ids are made from
   fixed names, so the counts are the same on every run. */
let edit_among_others_test = () => {
  open Haz3lcore;
  let parse = z => {
    ignore(MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp));
    ignore(MakeTerm.for_syntax(Zipper.unselect_and_zip(z)));
  };
  let versions = edit_versions("", 100);
  let round = (i: int): list(int) => {
    let versions = versions(i);
    parse(List.hd_exn(versions));
    List.concat_map(
      List.tl_exn(versions),
      ~f=z => {
        let calls = () => function_calls(() => parse(z));
        let first = calls();
        [first, calls()];
      },
    );
  };
  /* Fill the tables, which hold 8 large programs. */
  List.iter([4, 5, 6], ~f=i => List.iter(versions(i), ~f=parse));
  /* Few rounds, but among them are ones that share a bucket of 16, and ones
     that do not. */
  let rounds = List.map([7, 8, 9, 10], ~f=round);
  let series = List.transpose_exn(rounds);
  let names = [
    "1st edit",
    "1st edit again",
    "2nd edit",
    "2nd edit again",
    "3rd edit",
    "3rd edit again",
  ];
  List.iter2_exn(
    names,
    series,
    ~f=(name, calls) => {
      let least = List.reduce_exn(calls, ~f=min);
      let most = List.reduce_exn(calls, ~f=max);
      let counts = Printf.sprintf("%s: %d to %d calls", name, least, most);
      Printf.printf("PERF among others, %s\n", counts);
      check(
        bool,
        counts ++ ", within 1%",
        true,
        (most - least) * 100 < least,
      );
    },
  );
  /* Repeat hits on the 2nd and 3rd edits must cost the same as on the 1st,
     even though 3–4 versions of the same program share their bucket. */
  let repeat_hits =
    List.concat_map([1, 3, 5], ~f=idx => List.nth_exn(series, idx));
  let hit_min = List.reduce_exn(repeat_hits, ~f=min);
  let hit_max = List.reduce_exn(repeat_hits, ~f=max);
  let hit_counts =
    Printf.sprintf(
      "repeat hits across edits: %d to %d calls",
      hit_min,
      hit_max,
    );
  Printf.printf("PERF among others, %s\n", hit_counts);
  check(
    bool,
    hit_counts ++ ", within 1%",
    true,
    (hit_max - hit_min) * 100 < hit_min,
  );
  /* Misses can be just as steady. */
  let first =
    List.map([0, 2, 4], ~f=idx =>
      List.reduce_exn(List.nth_exn(series, idx), ~f=min)
    )
    |> List.reduce_exn(~f=min);
  check(
    bool,
    Printf.sprintf(
      "a repeat hit, %d, against a first parse, %d",
      hit_max,
      first,
    ),
    true,
    hit_max * 50 < first,
  );
};

/* Whole-program memo tables share BoundedMemo so
   repeat lookups on the newest version stay constant as versions and
   unrelated programs accumulate. */
let other_memos_among_others_test = () => {
  open Haz3lcore;
  let ctx =
    Language.Builtins.ctx_init(Some(Language.Operators.default_mode));
  let measure = seg =>
    ignore(Measured.of_program_segment(seg, Id.Map.empty, Id.Map.empty));
  let complete = seg => ignore(CanonicalCompletion.for_editor(seg));
  let statics = exp => ignore(Statics.mk(CoreSettings.on, ctx, exp));
  let check_table = (name, prepare, run) => {
    /* A semantic parse also seeds the completion table. Give each
       measurement its own ids so its first run really is cold. */
    let edits = edit_versions(name, 20);
    let versions = round => List.map(edits(round), ~f=prepare);
    /* Seed unrelated programs and earlier versions first. */
    List.iter([1, 2], ~f=i => List.iter(versions(i), ~f=run));
    let other = List.hd_exn(versions(2));
    let hits =
      List.concat_map([3, 4], ~f=i =>
        List.map(
          versions(i),
          ~f=v => {
            let cold = function_calls(() => run(v));
            let immediate = function_calls(() => run(v));
            /* A single last-result cache would miss when two editors alternate. */
            run(other);
            (cold, immediate, function_calls(() => run(v)));
          },
        )
      );
    let check_hits = (name, hits) => {
      let least = List.reduce_exn(hits, ~f=min);
      let most = List.reduce_exn(hits, ~f=max);
      let counts =
        Printf.sprintf("%s hits: %d to %d calls", name, least, most);
      Printf.printf("PERF among others, %s\n", counts);
      check(
        bool,
        counts ++ ", within 5%",
        true,
        (most - least) * 20 <= least,
      );
    };
    /* Misses can be just as steady. */
    List.iter(hits, ~f=((cold, immediate, alternating)) =>
      check(
        bool,
        Printf.sprintf(
          "%s: hits %d and %d against %d the first time",
          name,
          immediate,
          alternating,
          cold,
        ),
        true,
        max(immediate, alternating) * 5 < cold,
      )
    );
    let (_, immediate, alternating) = List.unzip3(hits);
    check_hits(name, immediate);
    check_hits(name ++ " alternating", alternating);
    /* BoundedMemo moves the entry to the back of its queue after a
       switch. That costs 31–33 calls here, independent of program size.
       A constant miss on every switch also passes both spread checks. */
    List.iter(hits, ~f=((_, immediate, alternating)) =>
      within_budget(
        name ++ " after switching editors",
        ~what=Calls,
        ~budget=immediate + 40,
        alternating,
      )
    );
  };
  let segment = z => Zipper.unselect_and_zip(z);
  check_table("MakeTerm.go", segment, seg => ignore(MakeTerm.go(seg)));
  check_table("MakeTerm.from_zip_for_sem_with_completion", Fn.id, z =>
    ignore(MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp))
  );
  check_table("Measured.of_program_segment", segment, measure);
  check_table("CanonicalCompletion.for_editor", segment, complete);
  check_table("Statics.mk", z => MakeTerm.go(segment(z)).term, statics);
};

/* After its last read, the first a is no longer a dependency of
   the intervening members. Only that first definition contains 1. */
let shadowed_member_test = () => {
  let members =
    List.init(40, ~f=i => Printf.sprintf("let b%d = %d; ", i, 100 + i))
    |> String.concat;
  let exp =
    AtOnce.exp(
      "module M = { let a = 1; let _ = a; " ++ members ++ "let a = 5 } in M.b0",
    );
  let (_, prev, _) = work(exp);
  let edited = replace_int_lit(~from=1, ~to_=71, exp);
  check(bool, "changed the first a", false, Exp.fast_equal(exp, edited));
  let (result, _, steps) = work(~prev, edited);
  check(dhexp_typ, "unchanged b0", parse_exp("100"), result);
  within_budget("edit before a shadowing binding", ~budget=62, steps);
};

/* Each entry shares its remaining items with the enclosing module.
   Marshal counts the shared parts of the program and values once. */
let module_cache_test = () => {
  let members =
    List.init(64, ~f=i => Printf.sprintf("let x%d = %d", i, i))
    |> String.concat(~sep="; ");
  let (result, cache, _) =
    work(AtOnce.exp("module M = { " ++ members ++ " } in M.x0"));
  check(dhexp_typ, "first export", parse_exp("0"), result);
  within_budget(
    "Cache for 64 module members",
    ~what=Bytes,
    ~budget=19064,
    String.length(Stdlib.Marshal.to_string(cache, [])),
  );
};

/* Doubling mixed let depth must not double the passes at every level. */
let nested_tuple_checks = () => {
  let calls = depth => {
    let src =
      List.fold(List.init(depth, ~f=Fn.id), ~init="0", ~f=(e, i) =>
        Printf.sprintf("let (f%d,x%d) = (fun _ -> 1,(%s)) in x%d", i, i, e, i)
      );
    let exp = parse_exp(src);
    function_calls(() => ignore(StandaloneProgram.statics_and_elab(exp)));
  };
  let small = calls(3);
  let large = calls(6);
  check(
    bool,
    Printf.sprintf("nested tuple checks: %d to %d calls", small, large),
    true,
    large < 5 * small,
  );
};

/* The extra work to compute a sibling is independent of recursion depth. */
let sibling_work = () => {
  let steps = (depth, sibling) => {
    let code =
      Printf.sprintf(
        {|let slow = fun n -> if n < 1 then 0 else 1 + slow(n - 1) in
          let (f, x) = (fun n -> if n < 1 then 0 else f(n - 1), %s) in f(%d) + x|},
        sibling,
        depth,
      );
    let (result, _, count) = work(parse_exp(code));
    check(dhexp_typ, code, parse_exp("4"), result);
    count;
  };
  let extra = depth => steps(depth, "slow(4)") - steps(depth, "4");
  let first = extra(0);
  check(bool, "the sibling does work", true, first > 0);
  check(
    int,
    Printf.sprintf("extra steps at depth 0 and depth 4 (%d)", first),
    first,
    extra(4),
  );
};

/* Walk the segments the renderer can ask for. Count a line only when
   its complete run is available, including its terminating break. */
let reused_lines = (before, after, seg) => {
  open Haz3lcore;
  let total = ref(0);
  let kept = ref(0);
  let rec scan = rest =>
    switch (rest) {
    | [] => ()
    | [_, ...tail] =>
      switch (Measured.line_at(rest, after)) {
      | None => scan(tail)
      | Some((line, rest')) =>
        incr(total);
        switch (Measured.line_at(rest, before)) {
        | Some((old, _)) when phys_equal(line, old) => incr(kept)
        | _ => ()
        };
        scan(rest');
      }
    };
  ignore(
    Segment.map_deep(
      s => {
        scan(s);
        s;
      },
      seg,
    ),
  );
  (total^, kept^);
};

/* An edit of the middle numeral changes one measured line. Each closed
   operand outside it still contributes its original terms. */
let definition_test = (~root=Sort.Exp, n, (name, per_line, text)) => {
  open Haz3lcore;
  let seg = Zipper.zip(AtOnce.zipper_at(~root, text));
  let edited =
    DefinitionExamples.replace(
      seg,
      DefinitionExamples.literal(n / 2),
      "77777",
    );
  let before = MakeTerm.go(seg);
  let after = MakeTerm.go(edited);
  let retained = MemberWork.retained(before, after);
  let expected =
    List.init(n, ~f=DefinitionExamples.literal) |> String.Set.of_list;
  let values =
    EditingPrelude.find_tiles(
      t =>
        switch (Tile.label(t)) {
        | [token] => Set.mem(expected, token)
        | _ => false
        },
      seg,
    );
  check(int, "one value per row", n, List.length(values));
  check(
    int,
    "unchanged values retained",
    n - 1,
    List.count(values, ~f=t =>
      phys_equal(
        Id.Map.find_exn(before.terms, t.id),
        Id.Map.find_exn(after.terms, t.id),
      )
    ),
  );
  let old = Measured.of_program_segment(seg, Id.Map.empty, Id.Map.empty);
  let fresh =
    Measured.of_program_segment(
      ~previous=old,
      edited,
      Id.Map.empty,
      Id.Map.empty,
    );
  let (total, lines) = reused_lines(old, fresh, edited);
  Printf.printf(
    "PERF %s: %d/%d terms and %d/%d lines retained\n%!",
    name,
    retained,
    Id.Map.length(before.terms),
    lines,
    total,
  );
  check(
    bool,
    "terms of untouched operands",
    true,
    retained >= per_line * (n - 1),
  );
  check(bool, "measured lines include all rows", true, total >= n);
  check(int, "lines remeasured", 1, total - lines);
};

let definition_tests = {
  open DefinitionExamples;
  let n = 64;
  List.map(definitions(n), ~f=((name, _, _) as item) =>
    test_case("One changed line in a " ++ name, `Quick, () =>
      definition_test(n, item)
    )
  )
  @ [
    test_case("One changed local definition at Mod", `Quick, () =>
      definition_test(~root=Mod, n, ("file", 2, member(n)))
    ),
  ]
  @ List.map([(1, ""), (2, "let y = x in ")], ~f=((k, prefix)) =>
      test_case(
        "Tables in short chains of length " ++ Int.to_string(k), `Quick, () =>
        definition_test(
          16,
          (
            "local table",
            8,
            "let f = fun x -> " ++ prefix ++ table(16) ++ " in 1",
          ),
        )
      )
    );
};

/* Doubling the number of error-marked projections should at most
   triple the work of converting them, including the ill-sorted labels. */
let nested_projection_test = () => {
  open MenhirParser;
  let rec nested = (n): AST.exp =>
    n == 0
      ? Var("y")
      : Dot(Var("x"), DynamicErrorHole(nested(n - 1), "DivideByZero"));
  let calls = depth => {
    let ast = nested(depth);
    function_calls(() => ignore(Conversion.Exp.of_menhir_ast(ast)));
  };
  let small = calls(4);
  let large = calls(8);
  let counts =
    Printf.sprintf(
      "error-marked projections: 4 levels %d calls, 8 levels %d calls",
      small,
      large,
    );
  Printf.printf("PERF %s\n", counts);
  check(bool, counts ++ ", at most triple", true, large <= 3 * small);
};

let tests = (
  "PerfBudgets",
  /* Measure a cold parse before other tests fill MakeTerm's program
     caches. Fresh ids force a miss, but evicting two earlier edits of a
     large program can charge their comparison to this unrelated parse. */
  cold_editor_tests
  @ [
    test_case("Nested tuple checks", `Slow, nested_tuple_checks),
    test_case(
      "A recursive tuple computes its sibling once",
      `Quick,
      sibling_work,
    ),
    test_case("Probe candidates stay small", `Quick, probe_test),
    test_case("Module cache size", `Quick, module_cache_test),
    test_case("Edit of a shadowed member", `Quick, shadowed_member_test),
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
    test_case(
      "A key in the middle of 900 lines: pieces searched within budget",
      `Quick,
      middle_key_test,
    ),
    test_case("Cold run: steps within budget", `Quick, cold_test),
    test_case("Re-run after an edit: steps within budget", `Quick, edit_test),
    test_case("Reuse after a livelit", `Quick, livelit_edit_test),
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
      "Single recursion: nodes within budget",
      `Quick,
      single_recursion_test,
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
      "Waiting code: a batch walks only what it finished",
      `Quick,
      waiting_code_test,
    ),
    test_case(
      "Edit: MakeTerm's work does not depend on the other programs kept",
      `Quick,
      edit_among_others_test,
    ),
    test_case(
      "Whole-program memos: repeat hits stay constant across versions",
      `Quick,
      other_memos_among_others_test,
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
    test_case(
      "Nested error-marked projections",
      `Quick,
      nested_projection_test,
    ),
  ]
  @ [test_case("Load a file once", `Quick, loading_test)]
  @ pasted_tests
  @ definition_tests
  @ [test_case("Complete a moved signature", `Quick, moved_signature)],
);
