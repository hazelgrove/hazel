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
        full: None,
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
    Evaluator.evaluate(~prev, ~eval_info, ~env=Builtins.env_init, program);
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

/* Comparing two long sequences must reach the last expression on a worker stack. */
let compare_last = () => {
  let sequence = last =>
    Fn.apply_n_times(
      ~n=1000,
      body => Exp.fresh(Seq(F.Exp.int(1), body)),
      F.Exp.int(last),
    );
  let same = Equality.syntactic.exp;
  let original = sequence(0);
  check(bool, "same final literal", true, same(original, sequence(0)));
  check(bool, "changed final literal", false, same(original, sequence(1)));
};

let tests = (
  "Small stack",
  [
    test_case(
      "A chain of 1,000 lets is evaluated from the results before",
      `Quick,
      reuse,
    ),
    test_case("A list of 4,000 numbers is pasted", `Quick, flat_list),
    test_case("compare through 1,000 semicolons", `Quick, compare_last),
  ],
);
