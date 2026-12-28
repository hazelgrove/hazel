/* Long programs with the stack that a browser gives. Chromium's worker has room
   for as many frames as node with --stack-size=500, and its page for as many as
   with 984, node's default (measured with Chromium 158). The other tests have
   8192 (run_node.sh), where these programs pass whatever is done to them.

   A new case needs a program whose preparation fits too: statics takes some 140
   nested definitions on the page, so the chains here are made as terms. */
open Alcotest;
open Haz3lcore;
open Language;
module F = IdTagged.FreshGrammar;

/* Reuse the bindings and their ids when changing just the last literal. */
let bindings = n =>
  List.init(n, ~f=_ =>
    (IdTagged.IdTag.fresh(), F.Pat.var("x"), F.Exp.int(1))
  );

/* let x = 1 in ... let x = 1 in LAST, and what the evaluator is told of it */
let chain = (bindings, last: Exp.t): (Exp.t, EvalInfo.t) => {
  let statics = ref(Id.Map.empty);
  let noted = (e: Exp.t) => {
    let entry: EvalInfo.entry = {
      program_term: e,
      co_ctx: CoCtx.empty,
      probing: {
        all: false,
        own: SubexpProbeTargets.empty,
        pin: None,
        full: None,
      },
    };
    statics := Id.Map.set(statics^, ~key=Exp.rep_id(e), ~data=entry);
    e;
  };
  let program =
    List.fold(bindings, ~init=noted(last), ~f=(body, (ann, pat, rhs)) =>
      noted(F.Exp.let_(~ann, pat, noted(rhs), body))
    );
  (
    program,
    {
      ...EvalInfo.empty,
      statics: statics^,
    },
  );
};

/* What the worker gets: a copy, in which the program shares nothing with the
   cache. */
let sent = (request: 'a): 'a =>
  Marshal.from_string(Marshal.to_string(request, []), 0);

let evaluate = (~prev=IncrEval.empty, (program, eval_info)) => {
  let (prev, program, eval_info) = sent((prev, program, eval_info));
  let (value, state) =
    Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, program);
  (value, state.incr_eval);
};

let count = Id.Map.length;

/* Check multiplicity as well as identity. A reused parent stands for
   every expression under it, even after the worker copies its entries. */
let check_frozen = (label, ids, cache) => {
  let sorted = List.sort(~compare=Id.compare);
  let actual = IncrEval.frozen_ids(cache);
  check(int, label, List.length(ids), List.length(actual));
  check(
    bool,
    label,
    true,
    List.equal(Id.equal, sorted(ids), sorted(actual)),
  );
};

let reuse = (n, ()) => {
  let bindings = bindings(n);
  let last = F.Exp.int(0);
  let (program, info) as request = chain(bindings, last);
  let (value, first) = evaluate(request);
  check(
    bool,
    "evaluates to zero",
    true,
    Equality.syntactic.exp(last, value),
  );
  check(
    int,
    "each expression has an entry",
    2 * n + 1,
    count(first.entries),
  );

  let (value, again) = evaluate(~prev=first, request);
  check(bool, "still zero", true, Equality.syntactic.exp(last, value));
  check(
    bool,
    "the program is reused as a whole",
    true,
    Id.Map.mem(again.reused, Exp.rep_id(program)),
  );
  check(int, "with every entry in it", 2 * n + 1, count(again.entries));
  check_frozen(
    "and all of it shows as reused",
    Id.Map.keys(info.statics),
    again,
  );
  let next = F.Exp.int(~ann=last.annotation, 2);
  let (value, after) = evaluate(~prev=again, chain(bindings, next));
  check(
    bool,
    "only the last digit changed",
    true,
    Equality.syntactic.exp(next, value),
  );
  check(
    bool,
    "old whole program invalid",
    false,
    Id.Map.mem(after.reused, Exp.rep_id(program)),
  );
  check_frozen(
    "keeps exactly the unchanged right hand sides",
    List.map(bindings, ~f=((_, _, rhs)) => Exp.rep_id(rhs)),
    after,
  );
  check(int, "still every entry", 2 * n + 1, count(after.entries));
};

let flat_list = (n, ()) => {
  let text =
    "[" ++ String.concat(~sep=", ", List.init(n, ~f=Int.to_string)) ++ "]";
  switch (FastParse.parsed_of_text(~root=Exp, text)) {
  | Error(why) => fail("the fast parser gave up: " ++ why)
  | Ok({ segment, _ }) =>
    let print = Printer.of_segment(~holes="?", ~refractors=[]);
    check(string, "read as written", text, print(segment));
    check(
      string,
      "spaced as written",
      text,
      print(SpaceNormalize.go(~canonicalize=true, segment)),
    );
  };
};

/* Each comparison must reach the final literal without using the stack
   once per definition. The two chains share neither syntax nor ids. */
let compare_last = (~erased, name, wrap) => {
  let chain = last => Fn.apply_n_times(~n=1000, wrap, F.Exp.int(last));
  let original = chain(0);
  let copy = chain(0);
  let changed = chain(1);
  let check_last = (how, same) => {
    check(bool, name ++ how ++ " equal", true, same(original, copy));
    check(bool, name ++ how ++ " changed", false, same(original, changed));
  };
  check_last(" syntax", Equality.syntactic.exp);
  check_last(" meaning", Equality.semantic.exp);
  let erase =
    Equality.equality({
      ...Equality.semantic_settings,
      ignore_dynamic_errors: true,
      ignore_ascriptions: true,
    });
  check_last(" ignoring wrappers", erase.exp);
  let bare = F.Exp.int(0);
  check(
    bool,
    name ++ " syntax keeps the form",
    false,
    Equality.syntactic.exp(original, bare),
  );
  check(bool, name ++ " on the left", erased, erase.exp(original, bare));
  check(bool, name ++ " on the right", erased, erase.exp(bare, original));
};

/* All forms that bind or sequence what follows, including erased filters. */
let comparisons = {
  let through = (~erased, (name, wrap)) =>
    test_case("compare through 1,000 " ++ name ++ " forms", `Quick, () =>
      compare_last(~erased, name, wrap)
    );
  F.(
    List.map(
      ~f=through(~erased=false),
      [
        ("let", body => Exp.let_(Pat.var("x"), Exp.int(1), body)),
        (
          "theorem",
          body => Exp.theorem(Pat.var("t"), Exp.bool(true), body),
        ),
        ("type", body => Exp.ty_alias(TPat.var("A"), Typ.int(), body)),
        ("use", body => Exp.use(Typ.int(), body)),
        (
          "module",
          body => Exp.module_exp(MPat.var("M"), Exp.module_([]), body),
        ),
        ("semicolon", body => Exp.seq(Exp.int(1), body)),
      ],
    )
    @ List.map(
        ~f=through(~erased=true),
        [
          (
            "filter",
            body =>
              Exp.filter(
                Filter({
                  pat: Exp.int(3),
                  act: (Eval, All),
                }),
                body,
              ),
          ),
          (
            "residue",
            body => Exp.filter(StepperFilter.residue(0, (Step, One)), body),
          ),
          ("parentheses", body => Exp.parens(body)),
          (
            "fold",
            body =>
              Exp.projector(
                {
                  kind: Fold,
                  model: "",
                },
                body,
              ),
          ),
          ("ascription", body => Exp.asc(body, Typ.int())),
          (
            "dynamic error",
            body => Exp.dynamic_error_hole(body, DivideByZero),
          ),
        ],
      )
  );
};

/* Keep a short edit and paste in Quick. The full run uses the entire
   programs that overflowed in the worker. */
let tests = (
  "Small stack",
  [
    test_case("reuse and edit 160 lets", `Quick, reuse(160)),
    test_case("paste a list of 1,200 numbers", `Quick, flat_list(1200)),
    test_case("reuse and edit 1,000 lets", `Slow, reuse(1000)),
    test_case("paste a list of 4,000 numbers", `Slow, flat_list(4000)),
  ]
  @ comparisons,
);
