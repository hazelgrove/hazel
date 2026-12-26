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

/* let x = 1 in ... let x = 1 in LAST, and what the evaluator is told of it */
let chain = (n: int, last: Exp.t): (Exp.t, EvalInfo.t) => {
  let statics = ref(Id.Map.empty);
  let noted = (e: Exp.t) => {
    let entry: EvalInfo.entry = {
      program_term: e,
      co_ctx: CoCtx.empty,
      probing: {
        all: false,
        own: SubexpProbeTargets.empty,
        pin: None,
      },
    };
    statics := Id.Map.set(statics^, ~key=Exp.rep_id(e), ~data=entry);
    e;
  };
  let program =
    Fn.apply_n_times(
      ~n,
      body =>
        noted(F.Exp.let_(F.Pat.var("x"), noted(F.Exp.int(1)), body)),
      noted(last),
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
  let (_, state) =
    Evaluator.evaluate(
      ~prev,
      ~eval_info,
      ~env=Builtins.env_for_evaluator(),
      program,
    );
  state.incr_eval;
};

let count = Id.Map.length;

let reuse = () => {
  let n = 1000;
  let (program, _) as request = chain(n, F.Exp.int(0));
  let first = evaluate(request);
  check(
    int,
    "each expression has an entry",
    2 * n + 1,
    count(first.entries),
  );

  let again = evaluate(~prev=first, request);
  check(
    bool,
    "the program is reused as a whole",
    true,
    Id.Map.mem(again.reused, Exp.rep_id(program)),
  );
  check(int, "with every entry in it", 2 * n + 1, count(again.entries));
  check(
    int,
    "and all of it shows as reused",
    2 * n + 1,
    List.length(IncrEval.frozen_ids(again)),
  );
};

let flat_list = () => {
  let text =
    "[" ++ String.concat(~sep=", ", List.init(4000, ~f=Int.to_string)) ++ "]";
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

/* Every form that the rest of a program can be in: a definition of a name (or
   of none) around an expression, and an expression that uses the name. */
let definitions: list((string, (string, Exp.t) => Exp.t, string => Exp.t)) = {
  let value = name => F.Exp.var(name);
  let filter =
    F.StepperFilter.filter({
      pat: F.Exp.var("$e"),
      act: (Eval, All),
    });
  [
    ("let", x => F.Exp.let_(F.Pat.var(x), F.Exp.int(1)), value),
    ("theorem", x => F.Exp.theorem(F.Pat.var(x), F.Exp.int(1)), value),
    ("module", x => F.Exp.module_exp(F.MPat.var(x), F.Exp.int(1)), value),
    (
      "type",
      x => F.Exp.ty_alias(F.TPat.var(x), F.Typ.int()),
      x => F.Exp.asc(F.Exp.int(1), F.Typ.var(x)),
    ),
    ("use", _ => F.Exp.use(F.Typ.int()), _ => F.Exp.int(1)),
    ("filter", _ => F.Exp.filter(filter), _ => F.Exp.int(1)),
    (";", _ => F.Exp.seq(F.Exp.int(1)), _ => F.Exp.int(1)),
  ];
};

let compared = () =>
  List.iter(
    definitions,
    ~f=((form, define, use)) => {
      let chain = (name, last) =>
        Fn.apply_n_times(~n=1000, define(name), last);
      let same = (how, expected, equal: Equality.equality, a, b) =>
        check(bool, form ++ ": " ++ how, expected, equal.exp(a, b));
      let a = chain("A", use("A"));
      List.iter(
        [
          ("syntactic", Equality.syntactic),
          ("semantic", Equality.semantic),
          ("remembering", Equality.syntactic_with_annotations_remembering()),
        ],
        ~f=((name, equal)) => {
          same(name ++ ", a copy", true, equal, a, chain("A", use("A")));
          same(
            name ++ ", another end",
            false,
            equal,
            a,
            chain("A", F.Exp.int(2)),
          );
        },
      );
      same("renamed", true, Equality.semantic, a, chain("B", use("B")));
      /* Bound on the left, free on the right. */
      if (!Equality.syntactic.exp(use("A"), use("B"))) {
        same("unbound", false, Equality.semantic, a, chain("B", use("A")));
      };
    },
  );

let tests = (
  "Small stack",
  [
    test_case(
      "A chain of 1,000 lets is evaluated from the results before",
      `Quick,
      reuse,
    ),
    test_case(
      "Chains of 1,000 definitions of each form are compared",
      `Quick,
      compared,
    ),
    test_case("A list of 4,000 numbers is pasted", `Quick, flat_list),
  ],
);
