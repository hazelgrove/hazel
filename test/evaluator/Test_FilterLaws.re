/* Laws of the stepper's filters, `debug eval|hide|stop|step(pattern) in body`,
   on random programs with random filters. */
open Language;
open Util;

/* ---- Running ---- */

let status = (e: Exp.t) =>
  EvaluatorStep.get_status(~settings=CoreSettings.on, e, Environment.empty);

/* The program without its filters and what they have left behind */
let erase = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let rec body = (e: Exp.t) =>
          switch (e.term) {
          | Filter(_, inner) => body(inner)
          /* Only Filter nodes carry actions or residues. Every other node
             must survive erasure. */
          | _ => e
          };
        continue(body(e));
      },
    e,
  );

/* Both comparisons already look through filters. A result must even
   keep its casts, while a displayed step can shed an ascription. */
let same_result = Equality.semantic.exp;
let same_step = Equality.ignoring_ascriptions.exp;

type run =
  | Ended({
      final: Exp.t,
      shown: list(Exp.t),
      states: list(Exp.t),
    })
  | TooLong
  | Broken(string, Exp.t);

/* The expression that a step is of */
let redex = (e, step) => {
  let id = EvaluatorStep.get_step_id(step);
  /* A step on a module can name an item inside it. */
  Exp.find_subterm(e, ~f=exp =>
    Id.equal(Exp.rep_id(exp), id)
    || (
      switch (exp.term) {
      | Module(items) =>
        List.exists(items, ~f=i =>
          List.mem(IdTagged.ids(i), id, ~equal=Id.equal)
        )
      | Filter(_)
      | Parens(_)
      | Projector(_)
      | Asc(_)
      | TypFun(_)
      | Fun(_)
      | BuiltinFun(_)
      | Dot(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Deferral(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_)
      | LabelLit(_)
      | ListLit(_)
      | Tuple(_)
      | TupleExtension(_)
      | Var(_)
      | Let(_)
      | Theorem(_)
      | Forall(_)
      | FixF(_)
      | TyAlias(_)
      | Use(_)
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Cons(_)
      | ListConcat(_)
      | Closure(_)
      | UnOp(_)
      | BinOp(_)
      | Match(_)
      | LivelitName(_)
      | Constructor(_)
      | ModuleExp(_)
      | FilterAction(_)
      | Wildcard(_) => false
      }
    )
  );
};

/* Take the steps that are automatic, and of those on offer the one that
   [choose] says, to the end. */
let run = (~limit=250, ~choose=_ => 0, ~check=(_, _) => None, e: Exp.t): run => {
  let rec go = (n, e, shown, states) => {
    let next = status(e);
    switch (check(e, next)) {
    | Some(why) => Broken(why, e)
    | None =>
      if (n == 0) {
        TooLong;
      } else {
        let take = (step, shown) =>
          switch (EvaluatorStep.take_step(step)) {
          | None => Broken("a step could not be taken", e)
          | Some(next) => go(n - 1, next, shown, [e, ...states])
          };
        switch (next) {
        | AutoStep(step) => take(step, shown)
        | AvailableSteps([]) =>
          Ended({
            final: e,
            shown: List.rev(shown),
            states: List.rev([e, ...states]),
          })
        | AvailableSteps(steps) =>
          let step = List.nth_exn(steps, choose(List.length(steps)));
          switch (redex(e, step)) {
          | None => Broken("a step on offer has no redex", e)
          | Some(r) => take(step, [r, ...shown])
          };
        };
      }
    };
  };
  go(limit, e, [], []);
};

/* ---- The properties ---- */

/* What a filter says of a step, stated once more and not as the stepper
   computes it: of all filters around an expression that holds the redex and
   that they match, and of all residues around the redex, the innermost one
   decides. Without any, the step is shown. */
let verdict = (e: Exp.t, id: Id.t): option(FilterAction.action) => {
  let found = ref(None);
  let scope = ref([]);
  let best = ref((0, FilterAction.Step));
  let offer = (level, act) =>
    if (level > fst(best^)) {
      best := (level, act);
    };
  let f_exp = (continue, e: Exp.t) => {
    let (scope0, best0) = (scope^, best^);
    switch (e.term) {
    | Filter(Filter(f), _) => scope := [f, ...scope^]
    | Filter(Residue(act, index), _) =>
      offer(List.length(scope^) - index, act)
    | Filter(Unresolved(_), _) => ()
    /* Every non-filter ancestor is a possible pattern match by definition.
     */
    | _ =>
      let n = List.length(scope^);
      List.iteri(scope^, ~f=(i, f: TermBase.filter) =>
        if (FilterMatcher.matches_exp(
              ~denv=Environment.empty,
              e,
              ~fenv=Environment.empty,
              f.pat,
            )) {
          offer(n - i, fst(f.act));
        }
      );
    };
    if (Id.equal(Exp.rep_id(e), id)) {
      found := Some(snd(best^));
    };
    let e = Option.is_some(found^) ? e : continue(e);
    scope := scope0;
    best := best0;
    e;
  };
  ignore(Exp.map_term(~f_exp, e): Exp.t);
  found^;
};

let hidden_by_settings = (e, step) =>
  Transition.should_hide_step_kind(
    ~settings=CoreSettings.on.evaluation,
    EvaluatorStep.get_step_kind(step),
  )
  || !CoreSettings.on.show_implicit_quantifiers
  && Option.exists(
       redex(e, step),
       ~f=ImplicitQuantification.is_implicit_typap,
     );

/* A step is on offer only if the innermost filter that speaks of it shows it,
   and is taken by itself only if that one, or a setting, hides it. */
let shows_what_filters_say =
    (e: Exp.t, next: EvaluatorStep.status): option(string) => {
  let is = (act, step) =>
    Option.exists(
      Option.bind(redex(e, step), ~f=r => verdict(e, Exp.rep_id(r))),
      ~f=FilterAction.equal_action(act),
    );
  switch (next) {
  | AutoStep(step) =>
    is(FilterAction.Eval, step) || hidden_by_settings(e, step)
      ? None : Some("a step is hidden that is to be shown")
  | AvailableSteps(steps) =>
    List.for_all(steps, ~f=st =>
      is(FilterAction.Step, st) && !hidden_by_settings(e, st)
    )
      ? None : Some("a step is shown that is to be hidden")
  };
};

/* The stepper offers nothing only where the program without filters has no
   step either. */
let stops_only_at_the_end =
    (e: Exp.t, next: EvaluatorStep.status): option(string) =>
  switch (next) {
  | AvailableSteps([]) =>
    switch (status(erase(e))) {
    | AvailableSteps([]) => None
    | AvailableSteps(_)
    | AutoStep(_) => Some("nothing to click before the end")
    }
  | AvailableSteps(_)
  | AutoStep(_) => None
  };

let both = (p, q, e, next) =>
  switch (p(e, next)) {
  | None => q(e, next)
  | Some(_) as some => some
  };

let same_steps = (a, b) =>
  List.length(a) == List.length(b) && List.for_all2_exn(a, b, ~f=same_step);

/* ---- Drawing filters ---- */

let filter = (act, pat, body) =>
  IdTagged.FreshGrammar.Exp.filter(~act, ~pat, body);
let any = () => IdTagged.FreshGrammar.Exp.wildcard(AnyExp);
let value = () => IdTagged.FreshGrammar.Exp.wildcard(AnyValue);

let int = (n, st) => Stdlib.Random.State.int(st, n);
let pick = Programs.pick;
let act = Programs.pick(FilterAction.all);

/* The expressions of a program that a filter can stand around */
let places = (e: Exp.t): list(Exp.t) => {
  let found = ref([]);
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | LivelitName(_)
    | Deferral(_)
    | DrvQuote(_)
    | BuiltinFun(_) => e
    /* a builtin function's own code */
    | FixF(_, _, Some(_))
    | Closure(_) => e
    | Ap(_, { term: LivelitName(_), _ }, _) =>
      found := [e, ...found^];
      e;
    | Filter(_)
    | Parens(_)
    | Projector(_)
    | Asc(_)
    | TypFun(_)
    | Fun(_)
    | Dot(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Undefined
    | Atom(_)
    | LabelLit(_)
    | ListLit(_)
    | Tuple(_)
    | TupleExtension(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | Match(_)
    | Constructor(_)
    | Module(_)
    | ModuleExp(_)
    | FilterAction(_)
    | Wildcard(_) =>
      found := [e, ...found^];
      continue(e);
    };
  ignore(Exp.map_term(~f_exp, e): Exp.t);
  found^;
};

/* A pattern that matches [e]: `e` with `$e` and `$v` in places */
let generalise = (st, e: Exp.t): Exp.t => {
  let first = ref(true);
  Exp.map_term(
    ~f_exp=
      (continue, e: Exp.t) => {
        let top = first^;
        first := false;
        switch (int(5, st)) {
        | 0
        | 1 when !top =>
          FilterMatcher.is_filter_value(Environment.empty, e)
          && int(2, st) == 0
            ? value() : any()
        | _ => continue(e)
        };
      },
    e,
  )
  |> Exp.replace_all_ids;
};

let part = (e, st) =>
  switch (places(e)) {
  | [] => e
  | [_, ..._] as parts => pick(parts, st)
  };
let pattern = (st, body: Exp.t, later: list(Exp.t)): Exp.t =>
  switch (int(12, st)) {
  | 0 => any()
  | 1 => value()
  /* what is in the body as it stands, */
  | 2
  | 3
  | 4 => generalise(st, part(body, st))
  /* or an expression that is there only later */
  | 5 => generalise(st, part(pick(later, st), st))
  /* or one that is stepped */
  | _ => generalise(st, pick(later, st))
  };

let place = (st, sites, later, e: Exp.t): Exp.t => {
  let at = pick(sites, st);
  let a = act(st);
  let pat = pattern(st, at, later);
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        Id.equal(Exp.rep_id(e), Exp.rep_id(at))
          ? filter(a, pat, e) : continue(e),
    e,
  );
};

/* ---- The programs ---- */

let show = QCheck_Util.show_core_exp;

let closed = (src: string): Exp.t =>
  Programs.parse(src)
  |> Test_Evaluator_Prelude.elaborate
  |> Substitution.in_exp(Builtins.env_init)
  |> Exp.replace_all_ids;

let options = (~stuck, ~size): Programs.options => {
  ...Programs.running,
  stuck,
  shadows: true,
  size,
};

/* A short source can still unroll many calls. Bound the unfiltered
   run too, before repeating it for all the trace properties. */
let cases = (~size, ~limit, ~max_chars=Int.max_value, stuck) => {
  let opts = options(~stuck, ~size);
  QCheck.make(
    ~print=
      ((src, seed, _, _)) =>
        Printf.sprintf("filter seed %d\n%s", seed, src),
    st => {
      let src =
        int(2, st) == 0
          ? Programs.gen_typed(opts, st).alone
          : Programs.gen(~one_result=true, opts, st);
      (src, int(1000000, st), limit, max_chars);
    },
  );
};

/* Choose sites in the original program so later filters never go into
   the pattern of an earlier one. Wrapping a term keeps its id. */
let decorate = (st, sites, p, later) =>
  List.fold(List.init(1 + int(4, st), ~f=Fn.id), ~init=p, ~f=(e, _) =>
    place(st, sites, later, e)
  );

let quiet = e => filter((Eval, All), any(), e);
let first = _ => 0;
let last = n => n - 1;

let fail = (name, e) => QCheck.Test.fail_reportf("%s\n%s", name, show(e));
let require = (name, e, holds) =>
  if (!holds) {
    fail(name, e);
  };

let trace = e =>
  switch (run(~limit=500, e)) {
  | Ended({ shown, _ }) => shown
  | Broken(why, at) => fail(why, at)
  | TooLong => fail("trace exceeded 500 steps", e)
  };

let expect = (name, e, expected) =>
  require(name, e, same_steps(trace(e), expected));

/* Every step shown to the user can be taken, even the ones this run passes over. */
let can_take_each = (_, next: EvaluatorStep.status) =>
  switch (next) {
  | AvailableSteps(steps)
      when
        List.exists(steps, ~f=s =>
          Option.is_none(EvaluatorStep.take_step(s))
        ) =>
    Some("an offered step cannot be taken")
  | AvailableSteps(_)
  | AutoStep(_) => None
  };

let check_state =
  both(stops_only_at_the_end, both(shows_what_filters_say, can_take_each));

let filtered_result = (choose, e) =>
  switch (run(~limit=500, ~choose, ~check=check_state, e)) {
  | Broken(why, at) => fail(why, at)
  | TooLong => fail("filters exhausted the step limit", e)
  | Ended({ final, _ }) => final
  };

/* All four actions on $e either suppress every step or show every eligible step. */
let blanket_actions = (p, all) => {
  expect("eval($e) shows nothing", quiet(p), []);
  expect("hide($e) shows nothing", filter((Eval, One), any(), p), []);
  expect("step($e) shows everything", filter((Step, All), any(), p), all);
  expect("stop($e) shows everything", filter((Step, One), any(), p), all);
};

/* A pattern absent from the whole run leaves the visible trace unchanged. */
let no_match = (st, p, all) =>
  expect(
    "an absent pattern has no effect",
    filter(act(st), Exp.fresh(Atom(String("nowhere in the program"))), p),
    all,
  );

/* Of two filters matching everything, only the inner one matters. */
let inner_wins = (st, p) => {
  let inner = filter(act(st), any(), p);
  expect(
    "the inner filter wins",
    filter(act(st), any(), inner),
    trace(inner),
  );
};

/* Repeating the same filter has no effect. */
let idempotent = (a, pat, once, shown) =>
  expect("twice is once", filter(a, Exp.replace_all_ids(pat), once), shown);

/* A filter on one tuple entry leaves both the steps and the order of its neighbour intact. */
let local_scope = (once, shown) => {
  let pair = (x, y) => Exp.fresh(Tuple([Unlabeled(x), Unlabeled(y)]));
  let neighbour = closed("10001 + 10002");
  expect(
    "left filter stays local",
    pair(once, neighbour),
    shown @ [neighbour],
  );
  expect(
    "right filter stays local",
    pair(neighbour, once),
    [neighbour, ...shown],
  );
};

/* A match on the whole program lasts until its value, even under a contrary outer filter. */
let holds_to_value = (whole, p, all) => {
  expect(
    "step lasts to the value",
    quiet(filter((Step, All), whole, p)),
    all,
  );
  expect("eval lasts to the value", filter((Eval, All), whole, p), []);
};

/* With inner filters too, a persistent match at the root has the effect of matching $e. */
let holds_within = (whole, inner) => {
  expect(
    "eval persists around inner filters",
    filter((Eval, All), whole, inner),
    trace(quiet(inner)),
  );
  expect(
    "step persists around inner filters",
    quiet(filter((Step, All), whole, inner)),
    trace(inner),
  );
};

let matches = (pat, e) =>
  FilterMatcher.matches_exp(
    ~denv=Environment.empty,
    e,
    ~fenv=Environment.empty,
    pat,
  );

/* $v never accepts a subterm that still has visible work. */
let no_work_left = sub =>
  if (matches(value(), sub)) {
    switch (run(~limit=50, sub)) {
    | Ended({ shown: [], _ }) => ()
    | Broken(why, at) => fail(why, at)
    | Ended(_)
    | TooLong => fail("$v accepted unfinished work", sub)
    };
  };

/* A constructor cannot make a program with visible steps into a value. */
let constructor_waits = (p, shown) =>
  if (!List.is_empty(shown)) {
    let wrapped =
      IdTagged.FreshGrammar.Exp.(ap(Forward, constructor("Some", None), p));
    require(
      "$v accepted a constructor before its argument was ready",
      wrapped,
      !matches(value(), wrapped),
    );
  };

/* A final value is a match. In stuck programs ValueChecker can also call
   a list or a partial application with a stuck part a value. */
let accepts_values = (stuck, sub) =>
  if (!stuck && ValueChecker.is_value(sub)) {
    switch (status(sub)) {
    | AvailableSteps([]) =>
      require("$v rejected a value", sub, matches(value(), sub))
    | AvailableSteps(_)
    | AutoStep(_) => ()
    };
  };

let check_values = (stuck, states) =>
  List.concat_map(states, ~f=places)
  |> List.iter(~f=sub => {
       no_work_left(sub);
       accepts_values(stuck, sub);
     });

let last_result = p =>
  switch (run(~limit=500, ~choose=last, p)) {
  | TooLong => fail("last choice exhausted the step limit", p)
  | Broken(why, at) => fail(why, at)
  | Ended({ final, _ }) => final
  };

/* The first choice preserves the result. So does the last when the
   original two orders agree. An early binding can leave different
   amounts of work under a stuck case arm even without filters. */
let preserves_result = (p, e, expected) => {
  let first_result = filtered_result(first, e);
  let last_filtered = filtered_result(last, e);
  require(
    "first choice changed the result",
    e,
    same_result(first_result, expected),
  );
  if (same_result(last_result(p), expected)) {
    require(
      "last choice changed the result",
      e,
      same_result(last_filtered, expected),
    );
  };
};

/* A sample also checks that occasional hiding really occurred across the run. */
let single_filter = (st, hid, p, states, all) => {
  let (a, pat) = (act(st), pattern(st, p, states));
  let once = filter(a, pat, p);
  let shown = trace(once);
  if (List.length(shown) < List.length(all)) {
    QuickAndSlow.reach(hid);
  };
  idempotent(a, pat, once, shown);
  local_scope(once, shown);
};

let properties = (hid, stuck, (src, seed, limit, max_chars)) => {
  /* Exclude long recursive definitions before even parsing a quick draw. */
  QCheck.assume(String.length(src) <= max_chars);
  let p = closed(src);
  let st = Stdlib.Random.State.make([|seed|]);
  switch (run(~limit, p)) {
  | TooLong => QCheck.assume_fail()
  | Broken(why, at) => fail(why, at)
  | Ended({ final, shown: all, states }) =>
    let later = List.is_empty(all) ? states : all @ [p];
    /* A quotation is opaque to places, but a filter can still wrap it. */
    let sites =
      switch (places(p)) {
      | [] => [p]
      | [_, ..._] as sites => sites
      };
    check_values(stuck, states);
    constructor_waits(p, all);
    let e = decorate(st, sites, p, later);
    let e = int(3, st) == 0 ? quiet(e) : e;
    preserves_result(p, e, final);
    blanket_actions(p, all);
    no_match(st, p, all);
    inner_wins(st, p);
    single_filter(st, hid, p, states, all);
    let whole = generalise(st, p);
    require(
      "a generalized pattern matches its source",
      p,
      matches(whole, p),
    );
    holds_to_value(whole, p, all);
    holds_within(whole, e);
    true;
  };
};

let law = (name, stuck) => {
  let hid = QuickAndSlow.aim(~minimum=1, "a sampled pattern hides a step");
  QuickAndSlow.law(
    ~quick=1,
    ~count=40,
    ~slow_cases=cases(~size=2, ~limit=250, stuck),
    ~aims=[hid],
    name,
    cases(~size=1, ~limit=5, ~max_chars=128, stuck),
    properties(hid, stuck),
  );
};

/* A hole anywhere in a list prevents the whole list from matching $v. */
let rejects_incomplete_list = ((before, after)) => {
  let entries = n => List.init(n, ~f=Int.to_string);
  let items = entries(before) @ ["?", ...entries(after)];
  let src = "[" ++ String.concat(~sep=", ", items) ++ "]";
  let list = Programs.parse(src);
  switch (list.term) {
  | ListLit((xs, _)) when List.length(xs) == before + after + 1 =>
    switch (List.nth_exn(xs, before).term) {
    | EmptyHole => !matches(value(), list) && !matches(value(), closed(src))
    /* Only an empty hole at the chosen index exercises the stated law. */
    | _ => fail("no hole at the chosen position", list)
    }
  /* Only a list of exactly the generated length can exercise the chosen
     index. */
  | _ => fail("expected a list with a hole", list)
  };
};

/* The binding and its use must both check, and evaluation must finish. */
let binding_observation = source => {
  let exp = Programs.parse(source);
  let (info, elab, map) =
    Statics.uexp_to_info_map(
      ~ancestors=[],
      ~ctx=Builtins.ctx_init(Some(Int)),
      exp,
      Statics.Map.empty,
    );
  require(
    "binding failed: " ++ source,
    elab,
    List.is_empty(Statics.Map.error_ids(map)),
  );
  let binder =
    switch (exp.term) {
    | Let(p, _, _) => Pat.rep_id(p)
    /* The law compares the binding itself as well as its application. */
    | _ => fail("missing source binding", exp)
    };
  let ty =
    switch (Statics.Map.ty_of(binder, map)) {
    | Some(ty) => ty
    | None => fail("no binder type", exp)
    };
  (ty, info.syn_ty, filtered_result(first, elab));
};

/* Filtering a definition preserves its binding, both types and the computed integer. */
let preserves_binding = (prefix, expected, program) => {
  let (binder, ty, result) = binding_observation(program(""));
  let (binder2, ty2, result2) = binding_observation(program(prefix));
  require(
    "binder type changed",
    result2,
    Equality.semantic.typ(binder, binder2),
  );
  require("call type changed", result2, Equality.semantic.typ(ty, ty2));
  require(
    "unexpected unfiltered result",
    result,
    same_result(result, expected),
  );
  require("call result changed", result2, same_result(result, result2));
};

let source_binding = ((action, n)) => {
  let prefix = "debug " ++ FilterAction.string_of_t(action) ++ "($e) in ";
  let arg = Int.to_string(n);
  let check = preserves_binding(prefix, Programs.parse(arg));
  check(w => "let f = " ++ w ++ "fun (x : a) -> x in f@<Int>(" ++ arg ++ ")");
  check(w =>
    "let (f, n) : (poly a -> a -> a, Int) = "
    ++ w
    ++ "(fun (x : a) -> x, "
    ++ arg
    ++ ") in f@<Int>(n)"
  );
  check(w => "let f = fun x -> " ++ w ++ "(x : a) in f@<Int>(" ++ arg ++ ")");
  check(w =>
    "let f = "
    ++ w
    ++ "fun n -> if n < 1 then 0 else 1 + f(n-1) in f("
    ++ arg
    ++ ")"
  );
  true;
};

let tests = (
  "FilterLaws",
  QuickAndSlow.law(
    ~quick=1,
    ~parts=2,
    ~count=20,
    "filters preserve source bindings",
    QCheck.pair(
      QCheck.oneof_list(FilterAction.all),
      QCheck.int_range(1, 3),
    ),
    source_binding,
  )
  @ law("filters preserve running programs", false)
  @ law("filters preserve programs with stuck parts", true)
  @ QuickAndSlow.law(
      ~quick=5,
      ~count=60,
      "$v rejects a list with a hole",
      QCheck.pair(QCheck.int_range(0, 4), QCheck.int_range(0, 4)),
      rejects_incomplete_list,
    ),
);
