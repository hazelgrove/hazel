/* Measures the comparisons that the reuse check of incremental evaluation can
   make (IncrEval.reuse_check_variant) against one another. Not a test: run by
   hand, for the comparison of #3385 with #2673.

   Usage: node --expose-gc --stack-size=8192 --require idb_stub.js
            reuse_compare.bc.js MODE ...
     agree corpus DIR...         every program there, up to 8 edits in a row
     agree generated SEED COUNT  generated programs, up to 8 edits in a row
     nodes malformed             programs with malformed parts, each node changed
     nodes corpus MOST DIR...    every program there, up to MOST nodes changed
     time CASE VARIANT PATH REPS CLOCK
     docs VARIANT PATH REPS DIR...
     memory CASE VARIANT PATH EDITS   in one process with statics, whose memo
                                 table also holds old programs
     malformed                   the malformed programs, evaluated
     record CASE EDITS DIR       the requests that the worker would get
     record-docs EDITS DIR DIR...   and those of the documentation programs
     replay-docs VARIANT EDITS DIR COUNT
     replay CASE VARIANT EDITS time|memory DIR
                                 those requests, in a process of their own
   PATH: `direct`, or `worker`, where requests and responses are encoded and
   decoded as they are for the worker. */
open Language;
open Haz3lcore;
module Js = Js_of_ocaml.Js;
module IncrTypes = Test_Evaluator_IncrTypes;

let now = (): float =>
  Js.Unsafe.meth_call(
    Js.Unsafe.get(Js.Unsafe.global, "performance"),
    "now",
    [||],
  )
  |> Js.float_of_number;
let gc = (): unit =>
  Js.Unsafe.fun_call(Js.Unsafe.get(Js.Unsafe.global, "gc"), [||]);
let heap_used = (): float => {
  gc();
  gc();
  Js.Unsafe.eval_string("process.memoryUsage().heapUsed")
  |> Js.float_of_number;
};

let env = Builtins.env_init;

let variants: list((string, IncrEval.reuse_check_variant)) = [
  ("plain", Plain),
  ("remembering", Remembering),
  ("hashed", Hashed),
  ("hash-then-remembering", Hash_then_remembering),
  ("hashed-per-evaluation", Hashed_per_evaluation),
];
let variant = name =>
  List.Assoc.find_exn(variants, name, ~equal=String.equal);

/* --- Evaluation, as WorkerServer does it --- */

type prepared = {
  elab: Exp.t,
  eval_info: EvalInfo.t,
};
type cache = IncrEval.t(EvaluatorState.t);

type outcome = {
  result: Exp.t,
  state: EvaluatorState.t,
  stream: cache,
  pass_ms: float,
  total_ms: float,
};

exception Too_many_steps;

/* What the worker gets when the client sends this */
let to_worker = ((prepared, prev: cache)): (prepared, cache) => {
  open WorkerServer;
  let message =
    ClientMessage.Evaluate({
      request_id: 0,
      batch: [
        (
          "",
          {
            expr: prepared.elab,
            eval_info_map: prepared.eval_info,
            prev,
          },
        ),
      ],
    });
  switch (Active.decode_request(Active.encode_request(message))) {
  | Evaluate({ batch: [(_, { expr, eval_info_map, prev })], _ }) => (
      {
        elab: expr,
        eval_info: eval_info_map,
      },
      prev,
    )
  | Evaluate(_) => failwith("another request")
  };
};
let to_client = ((result, state)): (Exp.t, EvaluatorState.t) => {
  open WorkerServer;
  let message =
    ServerMessage.Result({
      request_id: 0,
      response: [("", Ok((result, state)))],
      eval_time: Core.Time_ns.Span.zero,
    });
  switch (Active.decode_response(Active.encode_response(message))) {
  | Result({ response: [(_, Ok(answer))], _ }) => answer
  | _ => failwith("another response")
  };
};

let evaluate =
    (
      ~step_limit=20_000_000,
      ~worker: bool,
      ~same_elab: IncrEval.same_elab,
      ~prev: cache,
      prepared: prepared,
    )
    : outcome => {
  let ({ elab, eval_info }, prev) =
    worker ? to_worker((prepared, prev)) : (prepared, prev);
  let t0 = now();
  let stream =
    IncrEval.is_empty(prev)
      ? IncrEval.empty
      : ReusePass.reuse_pass(~same_elab, ~prev, ~eval_info, ~env, elab);
  let t1 = now();
  let evaluation =
    Evaluator.start_yielding_evaluation(
      ~same_elab,
      ~prev,
      ~eval_info,
      ~env,
      ~reuse_stream=stream,
      elab,
    );
  switch (Evaluator.run_yielding_slice(~step_budget=step_limit, evaluation)) {
  | EvaluationCompleted((result, state)) =>
    let t2 = now();
    let state = EvaluatorState.clear_transient(state);
    let (result, state) =
      worker ? to_client((result, state)) : (result, state);
    {
      result,
      state,
      stream,
      pass_ms: t1 -. t0,
      total_ms: t2 -. t0,
    };
  | EvaluationYielded(_) => raise(Too_many_steps)
  };
};

let prepare = (exp: Exp.t): prepared => {
  let (elab, eval_info) = StandaloneProgram.prepare(exp);
  {
    elab,
    eval_info,
  };
};

/* --- Programs --- */

let read_segment = (path: string): option(Segment.t) => {
  let text = In_channel.read_all(path);
  let text =
    if (Stdlib.Filename.check_suffix(path, ".hzt")) {
      let (_, sections) =
        List.fold(
          String.split_lines(text),
          ~init=("@code", []),
          ~f=((current, lines), line) =>
          switch (String.strip(line)) {
          | "@title"
          | "@prompt"
          | "@code"
          | "@test"
          | "@solution"
          | "@hint"
          | "@reference"
          | "@hints"
          | "@flags" => (String.strip(line), lines)
          | _ => (current, [(current, line), ...lines])
          }
        );
      let section = name =>
        List.rev(sections)
        |> List.filter_map(~f=((section, line)) =>
             String.equal(section, name) ? Some(line) : None
           )
        |> String.concat(~sep="\n");
      String.is_empty(String.strip(section("@solution")))
        ? section("@code") : section("@solution");
    } else {
      text;
    };
  let text = ParsedCorpus.normalize(text);
  let segment =
    switch (FastParse.of_text(~root=Exp, text)) {
    | Some(segment) => Some(segment)
    | None => ParsedCorpus.to_segment(~root=Exp, text)
    };
  segment;
};

let term_of = (segment: Segment.t): Exp.t => MakeTerm.go(segment).term;
let read_program = path => Option.map(read_segment(path), ~f=term_of);

let rec find_programs = (path: string): list(string) =>
  Stdlib.Sys.is_directory(path)
    ? Stdlib.Sys.readdir(path)
      |> Array.to_list
      |> List.sort(~compare=String.compare)
      |> List.concat_map(~f=entry =>
           find_programs(Stdlib.Filename.concat(path, entry))
         )
    : Stdlib.Filename.check_suffix(path, ".hz")
      || Stdlib.Filename.check_suffix(path, ".hzt")
        ? [path] : [];

/* --- Edits --- */

/* The expressions of a program that pass a test, outermost first, and the one
   numbered `index` among them replaced */
let edit_nth =
    (~index: int, ~at: Exp.t => bool, ~f: Exp.t => Exp.t, exp: Exp.t): Exp.t => {
  let count = ref(0);
  let visit = target => {
    count := 0;
    let f_exp = (continue, e: Exp.t) =>
      if (at(e)) {
        let here = Int.equal(count^, target);
        incr(count);
        here ? f(e) : continue(e);
      } else {
        continue(e);
      };
    TermBase.Exp.map_term(~f_exp, exp);
  };
  let unchanged = visit(-1);
  count^ == 0 ? unchanged : visit(index mod count^);
};

let anywhere = (_: Exp.t) => true;
let is_literal = (e: Exp.t) =>
  switch (e.term) {
  | Atom(Int(_) | Float(_) | String(_) | SInt(_) | Nat(_)) => true
  /* Every other form is no literal with a successor. */
  | _ => false
  };
let bump_literal = (e: Exp.t): Exp.t => {
  let term: Exp.term =
    switch (e.term) {
    | Atom(Int(n)) => Atom(Int(Util.Bigint.(n + of_int(1))))
    | Atom(Nat(n)) => Atom(Nat(Util.Bigint.(n + of_int(1))))
    | Atom(SInt(n)) => Atom(SInt(n + 1))
    | Atom(Float(f)) => Atom(Float(f +. 1.0))
    | Atom(String(s)) => Atom(String(s ++ "!"))
    /* Not a literal: is_literal is asked first. */
    | term => term
    };
  {
    ...e,
    term,
  };
};
type edit =
  | Of_law(IncrTypes.edit)
  | Bump(int)
  /* the same text typed again: new ids */
  | Retype(int)
  | Paste_all
  /* only what is shown changes */
  | Respell(int)
  /* a tile that lacks a shard, or is completed */
  | Mask(int)
  | Paren(int)
  | Unparen(int)
  /* back to the version before the last, the same terms */
  | Undo;

let show_edit =
  fun
  | Of_law(edit) => IncrTypes.show_edit(edit)
  | Bump(n) => Printf.sprintf("literal %d bumped", n)
  | Retype(n) => Printf.sprintf("expression %d retyped", n)
  | Paste_all => "all pasted again"
  | Respell(n) => Printf.sprintf("expression %d respelled", n)
  | Mask(n) => Printf.sprintf("expression %d completed or not", n)
  | Paren(n) => Printf.sprintf("expression %d in parentheses", n)
  | Unparen(n) => Printf.sprintf("parentheses %d removed", n)
  | Undo => "undo";

let gen_edit = (st): edit => {
  let n = QCheck.Gen.int_range(0, 9999, st);
  switch (QCheck.Gen.int_range(0, 13, st)) {
  | 0
  | 1
  | 2
  | 3 => Of_law(IncrTypes.gen_edit(st))
  | 4
  | 5 => Bump(n)
  | 6
  | 7 => Retype(n)
  | 8 => Respell(n)
  | 9 => Mask(n)
  | 10 => Paren(n)
  | 11 => Unparen(n)
  | 12 => Undo
  | _ => IncrTypes.percent(30, st) ? Paste_all : Undo
  };
};

let a_mask: list((Id.t, IdTagged.IdTag.incomplete_mask)) = [
  (
    Id.mk(),
    {
      present: [0],
      prefixes: [],
    },
  ),
];

let apply_edit = (edit, ~before: Exp.t, exp: Exp.t): Exp.t =>
  switch (edit) {
  | Of_law(edit) => IncrTypes.apply_edit(edit, exp)
  | Bump(index) => edit_nth(~index, ~at=is_literal, ~f=bump_literal, exp)
  | Retype(index) =>
    edit_nth(~index, ~at=anywhere, ~f=Exp.replace_all_ids, exp)
  | Paste_all => Exp.replace_all_ids(exp)
  | Respell(index) =>
    edit_nth(
      ~index,
      ~at=anywhere,
      ~f=
        e =>
          {
            ...e,
            annotation: {
              ...e.annotation,
              lexeme: Some("respelled" ++ Int.to_string(index mod 3)),
            },
          },
      exp,
    )
  | Mask(index) =>
    edit_nth(
      ~index,
      ~at=anywhere,
      ~f=
        e =>
          {
            ...e,
            annotation: {
              ...e.annotation,
              incomplete:
                List.is_empty(e.annotation.incomplete) ? a_mask : [],
            },
          },
      exp,
    )
  | Paren(index) =>
    edit_nth(~index, ~at=anywhere, ~f=e => Exp.fresh(Parens(e)), exp)
  | Unparen(index) =>
    edit_nth(
      ~index,
      ~at=
        e =>
          switch (e.term) {
          | Parens(_) => true
          /* Only parentheses can be removed. */
          | _ => false
          },
      ~f=
        e =>
          switch (e.term) {
          | Parens(inner) => inner
          /* As above */
          | _ => e
          },
      exp,
    )
  | Undo => before
  };

/* --- Agreement --- */

/* With REUSE_CONTROL set, `hashed` is one that is wrong: it does not see what
   only changes how a program is shown. The differences have to be found. */
let control = Option.is_some(Stdlib.Sys.getenv_opt("REUSE_CONTROL"));
let comparison = (variant: IncrEval.reuse_check_variant): IncrEval.same_elab =>
  switch (variant) {
  | Hashed when control => Exp.fast_equal
  | Plain
  | Remembering
  | Hashed
  | Hash_then_remembering
  | Hashed_per_evaluation => IncrEval.same_elab_of(variant)
  };

/* SHARD=i/n: every nth program, from the ith on */
let (shard, shards) =
  switch (
    Option.map(Stdlib.Sys.getenv_opt("SHARD"), ~f=String.split(~on='/'))
  ) {
  | Some([i, n]) => (Int.of_string(i), Int.of_string(n))
  | Some(_) => failwith("SHARD is not i/n")
  | None => (0, 1)
  };

type tally = {
  mutable programs: int,
  mutable edits: int,
  mutable skipped: int,
  mutable questions: int,
  mutable yes: int,
  mutable entries: int,
  mutable samples: int,
  mutable different_answers: int,
  mutable different_runs: int,
  mutable not_fresh: int,
};
let tally = {
  programs: 0,
  edits: 0,
  skipped: 0,
  questions: 0,
  yes: 0,
  entries: 0,
  samples: 0,
  different_answers: 0,
  different_runs: 0,
  not_fresh: 0,
};

/* A different answer to the same question is reported with the innermost pair
   that is answered differently. */
let innermost_disagreement = (ask1, ask2, a: Exp.t, b: Exp.t) => {
  let parts = (e: Exp.t) => {
    let found = ref([]);
    let f_exp = (continue, e: Exp.t) => {
      found := [e, ...found^];
      continue(e);
    };
    ignore(TermBase.Exp.map_term(~f_exp, e));
    List.rev(found^);
  };
  switch (List.zip(parts(a), parts(b))) {
  | Ok(pairs) =>
    List.filter(pairs, ~f=((a, b)) => !Bool.equal(ask1(a, b), ask2(a, b)))
    |> List.last
    |> Option.value(~default=(a, b))
  | Unequal_lengths => (a, b)
  };
};

let clip = s => String.length(s) > 700 ? String.prefix(s, 700) ++ "..." : s;

let compare_runs =
    (~name: string, ~worker: bool, ~step_limit, ~probing, ~edits, exp: Exp.t)
    : unit => {
  let prepare = (probing, exp) => {
    let (info_map, elab) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
    let probes = IncrTypes.probes_of(exp, probing);
    {
      elab,
      eval_info:
        Test_Evaluator_Prelude.eval_info_with_probes(
          probes,
          exp,
          info_map,
          elab,
        ),
    };
  };
  let run = (~prev, same_elab, prepared) => {
    let questions = ref([]);
    let same_elab = (a, b) => {
      let answer = same_elab(a, b);
      questions := [(Exp.rep_id(a), answer), ...questions^];
      answer;
    };
    let outcome = evaluate(~step_limit, ~worker, ~same_elab, ~prev, prepared);
    (outcome, questions^);
  };
  let first = prepare(probing, exp);
  let (start, _) = run(~prev=IncrEval.empty, (_, _) => false, first);
  tally.programs = tally.programs + 1;
  let prevs = List.map(variants, ~f=_ => start.state.incr_eval);
  ignore(
    List.fold(
      edits,
      ~init=(exp, exp, prevs),
      ~f=((before, exp, prevs), edit) => {
        let report = what =>
          Printf.printf(
            "DIFFERENCE %s, %s (%s): %s\n%!",
            name,
            show_edit(edit),
            worker ? "worker" : "direct",
            what,
          );
        let edited = apply_edit(edit, ~before, exp);
        switch (prepare(probing, edited)) {
        | exception exn =>
          tally.skipped = tally.skipped + 1;
          Printf.printf("skipped %s: %s\n", name, clip(Exn.to_string(exn)));
          (before, exp, prevs);
        | prepared =>
          tally.edits = tally.edits + 1;
          let (fresh, _) =
            run(~prev=IncrEval.empty, (_, _) => false, prepared);
          /* Every comparison asked each question that one of them is asked */
          let asked = ref([]);
          let judge = {
            let all =
              List.map(variants, ~f=((name, variant)) =>
                (name, comparison(variant))
              );
            (
              (a, b) => {
                let answers =
                  List.map(all, ~f=((name, ask)) => (name, ask(a, b)));
                let plain = snd(List.hd_exn(answers));
                tally.questions = tally.questions + 1;
                if (plain) {
                  tally.yes = tally.yes + 1;
                };
                List.iter(answers, ~f=((variant_name, answer)) =>
                  if (!Bool.equal(answer, plain)) {
                    asked := [(variant_name, a, b, answer), ...asked^];
                  }
                );
                plain;
              }
            );
          };
          ignore(run(~prev=List.hd_exn(prevs), judge, prepared));
          List.iter(
            asked^,
            ~f=((variant_name, a, b, answer)) => {
              tally.different_answers = tally.different_answers + 1;
              let ask = comparison(variant(variant_name));
              let (a, b) =
                innermost_disagreement(
                  Exp.fast_equal_with_annotations,
                  ask,
                  a,
                  b,
                );
              report(
                Printf.sprintf(
                  "%s says %b, plain %b, of\n  %s\n  %s",
                  variant_name,
                  answer,
                  !answer,
                  clip(Sexp.to_string(Exp.sexp_of_t(a))),
                  clip(Sexp.to_string(Exp.sexp_of_t(b))),
                ),
              );
            },
          );
          let runs =
            List.map2_exn(variants, prevs, ~f=((_, variant), prev) =>
              run(~prev, comparison(variant), prepared)
            );
          let (plain, plain_questions) = List.hd_exn(runs);
          let samples = (o: outcome) => EvaluatorState.get_probes(o.state);
          tally.entries = tally.entries + Id.Map.length(plain.stream.entries);
          tally.samples =
            tally.samples
            + Id.Map.fold(samples(plain), ~init=0, ~f=(~key as _, ~data, n) =>
                n + List.length(data)
              );
          let same_samples = (a, b) =>
            switch (
              Test_Evaluator_Prelude.check_same_samples(
                "samples",
                edited,
                samples(a),
                samples(b),
              )
            ) {
            | () => None
            | exception exn => Some(clip(Exn.to_string(exn)))
            };
          List.iter2_exn(
            variants,
            runs,
            ~f=((variant_name, _), (o, questions)) => {
              let differs = what => {
                tally.different_runs = tally.different_runs + 1;
                report(variant_name ++ ": " ++ what);
              };
              let keys = (o: outcome) => Id.Map.keys(o.stream.entries);
              if (!List.equal(Id.equal, keys(o), keys(plain))) {
                differs("other entries reused");
              };
              if (!
                    List.equal(
                      ((id1, a1), (id2, a2)) =>
                        Id.equal(id1, id2) && Bool.equal(a1, a2),
                      questions,
                      plain_questions,
                    )) {
                differs("other questions or answers");
              };
              if (!Exp.fast_equal_with_annotations(o.result, plain.result)) {
                differs("another result");
              };
              Option.iter(same_samples(plain, o), ~f=differs);
              /* and against evaluation from scratch */
              let not_fresh = what => {
                tally.not_fresh = tally.not_fresh + 1;
                report(variant_name ++ ", against scratch: " ++ what);
              };
              if (!
                    Equality.(
                      equality({
                        ...semantic_settings,
                        ignore_explicit_unlabelling: false,
                        ignore_unknown_provenance: false,
                      })
                    ).
                      exp(
                      fresh.result,
                      o.result,
                    )) {
                not_fresh("another result");
              };
              Option.iter(same_samples(fresh, o), ~f=not_fresh);
            },
          );
          (exp, edited, List.map(runs, ~f=((o, _)) => o.state.incr_eval));
        };
      },
    ),
  );
};

let agree = (programs: list((string, unit => option(Exp.t))), ~seed) => {
  List.iteri(programs, ~f=(i, (name, program)) =>
    List.iter(
      i mod shards == shard ? [false, true] : [],
      ~f=worker => {
        let st = Stdlib.Random.State.make([|seed, i|]);
        let probing = IncrTypes.gen_probing(st);
        let edits =
          List.init(QCheck.Gen.int_range(1, 8, st), ~f=_ => gen_edit(st));
        switch (program()) {
        | None => Printf.printf("unparsed %s\n%!", name)
        | Some(exp) =>
          try(
            compare_runs(
              ~name,
              ~worker,
              ~step_limit=300_000,
              ~probing,
              ~edits,
              exp,
            )
          ) {
          | exn =>
            tally.skipped = tally.skipped + 1;
            Printf.printf(
              "stopped %s: %s\n%!",
              name,
              clip(Exn.to_string(exn)),
            );
          }
        };
      },
    )
  );
  Printf.printf(
    "programs (each direct and through the worker) %d, edits %d, skipped or stopped %d, questions %d of which yes %d, entries reused %d, samples %d; different answers %d, different runs %d, different from scratch %d\n%!",
    tally.programs,
    tally.edits,
    tally.skipped,
    tally.questions,
    tally.yes,
    tally.entries,
    tally.samples,
    tally.different_answers,
    tally.different_runs,
    tally.not_fresh,
  );
};

/* --- One node changed --- */

/* Programs with malformed parts, which are compared by rules of their own */
let malformed = [
  "type A B = Int in 1",
  "type A + B = Int in let x : A = 1 in x",
  "type 1 2 = Int in 1",
  "let x y = 1 in x",
  "let (x 2, z) = 1 in x",
  "case 1 | 2 3 => 4 | x => 5 end",
  "case 1 2 end",
  "case 1 | 2 => 3 4 end",
  "fun x y -> 1 2 3",
  "1 + (2 3 : Int Int)",
  "module M = { let a = 1 2; 3 4 } in M.a",
  "module M = { type A B = Int; let a = 1 } in M.a",
  "typfun a b -> 1",
  "let f : poly a b -> Int = ? in f",
  "(a=1, 2=3, _=4, ?=5)",
  "let (a=x, ?=y) : (a=Int, ?=Int) = (1, 2) in x",
];

type change_of_node =
  | Shown_otherwise
  | Another_mask
  | Another_term;

/* `exp` with this change of the node numbered `at`, of any sort, and how many
   nodes there are. */
let changed_sort = ref("");
let change_node = (change, ~at: int, exp: Exp.t): (Exp.t, int) => {
  let count = ref(0);
  let node =
      (type t, sort_name, another: t, continue, node: IdTagged.t(t))
      : IdTagged.t(t) => {
    let here = Int.equal(count^, at);
    if (here) {
      changed_sort := sort_name;
    };
    incr(count);
    if (!here) {
      continue(node);
    } else {
      switch (change) {
      | Shown_otherwise => {
          ...node,
          annotation: {
            ...node.annotation,
            lexeme: Some("otherwise"),
          },
        }
      | Another_mask => {
          ...node,
          annotation: {
            ...node.annotation,
            incomplete: a_mask,
          },
        }
      | Another_term => {
          ...node,
          term: another,
        }
      };
    };
  };
  let changed =
    TermBase.Exp.map_term(
      ~f_exp=
        (continue, e) =>
          node("exp", Invalid("otherwise"): Exp.term, continue, e),
      ~f_pat=
        (continue, p) =>
          node("pat", Invalid("otherwise"): Pat.term, continue, p),
      ~f_typ=
        (continue, t) =>
          node(
            "typ",
            Var(TyVar.of_written("Otherwise")): Typ.term,
            continue,
            t,
          ),
      ~f_tpat=
        (continue, t) =>
          node("tpat", Invalid("otherwise"): TPat.term, continue, t),
      ~f_rul=
        (continue, r) =>
          node("rul", Invalid("otherwise"): Rul.term, continue, r),
      ~f_mod=
        (continue, m) =>
          node("mod", Invalid("otherwise"): TermBase.Mod.term, continue, m),
      ~f_sig=
        (continue, s) =>
          node("sig", Invalid("otherwise"): TermBase.Sig.term, continue, s),
      ~f_mpat=
        (continue, m) =>
          node(
            "mpat",
            Invalid("otherwise"): TermBase.MPat.term,
            continue,
            m,
          ),
      ~f_label=
        (continue, l) =>
          node("label", Invalid("otherwise"): Label.term, continue, l),
      exp,
    );
  (changed, count^);
};

/* Each comparison asked about each elaboration and the same with one node
   changed, whichever of up to `most` spread evenly; and whether it says that
   they are the same, which is never right. */
let nodes = (~most: int, programs: list((string, unit => option(Exp.t)))) => {
  let asked = ref(0);
  let differences = ref(0);
  let missed = ref([]);
  List.iteri(programs, ~f=(i, (name, program)) =>
    if (i mod shards == shard) {
      switch (
        Option.map(program(), ~f=exp =>
          snd(
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp),
          )
        )
      ) {
      | None => Printf.printf("unparsed %s\n%!", name)
      | exception exn =>
        Printf.printf("stopped %s: %s\n%!", name, clip(Exn.to_string(exn)))
      | Some(elab) =>
        let (_, size) = change_node(Shown_otherwise, ~at=-1, elab);
        let step = Int.max(1, size / most);
        List.iter(
          [
            ("shown otherwise", Shown_otherwise),
            ("another mask", Another_mask),
            ("another term", Another_term),
          ],
          ~f=((change_name, change)) =>
          List.iter(
            List.range(~stride=step, 0, size),
            ~f=at => {
              let (changed, _) = change_node(change, ~at, elab);
              let sort_of_node = changed_sort^;
              List.iter(
                [(elab, changed), (changed, elab)],
                ~f=((a, b)) => {
                  let answers =
                    List.map(variants, ~f=((name, variant)) =>
                      (name, comparison(variant, a, b))
                    );
                  let plain = snd(List.hd_exn(answers));
                  incr(asked);
                  if (!
                        List.for_all(answers, ~f=((_, x)) =>
                          Bool.equal(x, plain)
                        )) {
                    incr(differences);
                    Printf.printf(
                      "DIFFERENCE %s, node %d of %d %s: %s\n%!",
                      name,
                      at,
                      size,
                      change_name,
                      String.concat(
                        ~sep=", ",
                        List.map(answers, ~f=((name, x)) =>
                          Printf.sprintf("%s %b", name, x)
                        ),
                      ),
                    );
                  } else if (plain) {
                    missed :=
                      [
                        (name, change_name ++ " " ++ sort_of_node, at),
                        ...missed^,
                      ];
                  };
                },
              );
            },
          )
        );
      };
    }
  );
  List.iter(missed^, ~f=((name, change, at)) =>
    Printf.printf("ALL SAY SAME %s, node %d %s\n", name, at, change)
  );
  Printf.printf(
    "nodes: asked %d, different answers %d, all say same %d\n%!",
    asked^,
    differences^,
    List.length(missed^),
  );
};

/* The malformed programs evaluated, then with one node of the program changed:
   whether each comparison leads to the result that evaluation from scratch
   gives, as it is printed. */
let malformed_runs = () => {
  let differences = ref(0);
  let runs = ref(0);
  let printed = e =>
    ExpToSegment.exp_to_segment(
      ~settings=ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
      e,
    )
    |> Haz3lcore.Printer.of_segment(~holes="?");
  List.iter(malformed, ~f=text =>
    switch (Option.map(ParsedCorpus.to_segment(~root=Exp, text), ~f=term_of)) {
    | None => ()
    | Some(exp) =>
      let (_, size) = change_node(Another_term, ~at=-1, exp);
      List.iter(List.range(0, size), ~f=at =>
        try({
          let (edited, _) = change_node(Another_term, ~at, exp);
          let run = (~prev, same_elab, exp) =>
            evaluate(
              ~step_limit=100_000,
              ~worker=false,
              ~same_elab,
              ~prev,
              prepare(exp),
            );
          let first = run(~prev=IncrEval.empty, (_, _) => false, exp);
          let scratch =
            printed(
              run(~prev=IncrEval.empty, (_, _) => false, edited).result,
            );
          List.iter(
            variants,
            ~f=((name, variant)) => {
              incr(runs);
              let result =
                printed(
                  run(
                    ~prev=first.state.incr_eval,
                    comparison(variant),
                    edited,
                  ).
                    result,
                );
              if (!String.equal(result, scratch)) {
                incr(differences);
                Printf.printf(
                  "STALE %s, node %d (%s) changed, %s: %s, from scratch %s\n",
                  text,
                  at,
                  changed_sort^,
                  name,
                  result,
                  scratch,
                );
              };
            },
          );
        }) {
        | exn =>
          Printf.printf(
            "stopped %s at %d: %s\n",
            text,
            at,
            clip(Exn.to_string(exn)),
          )
        }
      );
    }
  );
  Printf.printf("malformed runs %d, stale %d\n%!", runs^, differences^);
};

/* --- Times --- */

/* A program, and the ids of its literals in the order of the text. (A term is
   not visited in that order.) */
let with_literals = (segment: Segment.t): (Exp.t, list(Id.t)) => {
  let parsed = MakeTerm.go(segment);
  let literals =
    List.filter_map(Segment.IDs.all(segment), ~f=id =>
      switch (Id.Map.find(parsed.terms, id)) {
      | Some(Exp(e)) when is_literal(e) => Some(Exp.rep_id(e))
      /* What is no expression is no literal of one. */
      | Some(_)
      | None => None
      }
    );
  (parsed.term, literals);
};
let parse = text =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | Some(segment) => with_literals(segment)
  | None => failwith("does not parse")
  };
let bump_at = (id: Id.t, exp: Exp.t): Exp.t =>
  edit_nth(
    ~index=0,
    ~at=e => is_literal(e) && Id.equal(Exp.rep_id(e), id),
    ~f=bump_literal,
    exp,
  );

let lets = n =>
  "let x0 = 1 in\n"
  ++ String.concat(
       List.init(n - 1, ~f=i =>
         Printf.sprintf("let x%d = x%d + 1 in\n", i + 1, i)
       ),
     )
  ++ Printf.sprintf("x%d", n - 1);
/* #2673's benchmark */
let functions = n =>
  String.concat(
    List.init(n, ~f=i =>
      Printf.sprintf(
        "let f%d = fun x -> if x < %d then (x + %d, [x, x * 2, x * 3], \"s%d\") else (x - 1, [x], \"t\") in\n",
        i,
        i,
        i,
        i,
      )
    ),
  )
  ++ "("
  ++ String.concat(
       ~sep=", ",
       List.init(n, ~f=i => Printf.sprintf("f%d(%d)", i, i)),
     )
  ++ ")";

/* The next version of a program, from the one before it and that before */
type case = {
  program: Exp.t,
  next: (~before: Exp.t, Exp.t) => Exp.t,
};

let is_let = (e: Exp.t) =>
  switch (e.term) {
  | Let(_) => true
  /* Every other form is not a line of these programs. */
  | _ => false
  };
/* The definition of a line typed again */
let retype_line = (index, exp) =>
  edit_nth(
    ~index,
    ~at=is_let,
    ~f=
      e =>
        switch (e.term) {
        | Let(p, def, body) =>
          switch (
            Exp.replace_all_ids(
              Exp.fresh(Let(p, def, Exp.fresh(EmptyHole))),
            ).
              term
          ) {
          | Let(p, def, _) => {
              ...e,
              term: Let(p, def, body),
            }
          /* New ids do not change the form. */
          | _ => e
          }
        /* is_let is asked first. */
        | _ => e
        },
    exp,
  );

let case = (name): case => {
  let bump = (id, ~before as _, exp) => bump_at(id, exp);
  /* One edit, then undone and redone in turn: each time the very terms of the
     version before the last */
  let undo = id => {
    let edited = ref(false);
    (~before, exp) =>
      if (edited^) {
        before;
      } else {
        edited := true;
        bump_at(id, exp);
      };
  };
  let (lets500, literals) = parse(lets(500));
  let line = List.nth_exn(literals);
  let of_lets = next => {
    program: lets500,
    next,
  };
  switch (name) {
  | "lets-last" => of_lets(bump(line(499)))
  | "lets-middle" => of_lets(bump(line(250)))
  | "lets-first" => of_lets(bump(line(0)))
  | "functions-last" =>
    let (program, literals) = parse(functions(400));
    {
      program,
      next: bump(List.last_exn(literals)),
    };
  | "undo-last" => of_lets(undo(line(499)))
  | "undo-middle" => of_lets(undo(line(250)))
  | "retype-last" => of_lets((~before as _, exp) => retype_line(499, exp))
  | "retype-middle" => of_lets((~before as _, exp) => retype_line(250, exp))
  | "retype-functions" => {
      program: fst(parse(functions(400))),
      next: (~before as _, exp) => retype_line(399, exp),
    }
  | "respell-last" =>
    let n = ref(0);
    of_lets((~before as _, exp) => {
      incr(n);
      edit_nth(
        ~index=0,
        ~at=e => Id.equal(Exp.rep_id(e), line(499)),
        ~f=
          e =>
            {
              ...e,
              annotation: {
                ...e.annotation,
                lexeme: Some(Int.to_string(n^)),
              },
            },
        exp,
      );
    });
  | "paste" => of_lets((~before as _, exp) => Exp.replace_all_ids(exp))
  | "same" => of_lets((~before as _, exp) => exp)
  | path when Stdlib.Sys.file_exists(path) =>
    let (program, literals) =
      with_literals(Option.value_exn(read_segment(path)));
    {
      program,
      next: (~before as _, exp) =>
        switch (List.last(literals)) {
        | Some(id) => bump_at(id, exp)
        | None => exp
        },
    };
  | _ => failwith("no case " ++ name)
  };
};

/* The time spent in the comparison itself */
let clocked =
    (same_elab: IncrEval.same_elab): (IncrEval.same_elab, ref(float)) => {
  let spent = ref(0.);
  (
    (a, b) => {
      let t0 = now();
      let answer = same_elab(a, b);
      spent := spent^ +. (now() -. t0);
      answer;
    },
    spent,
  );
};

/* `scratch` is evaluation without a cache. */
let same_elab_named = name =>
  String.equal(name, "scratch")
    ? (_, _) => false : IncrEval.same_elab_of(variant(name));

let warm_up = 3;

let time = (~name, ~variant_name, ~worker, ~reps, ~clock) => {
  let scratch = String.equal(variant_name, "scratch");
  let { program, next } = case(name);
  let run = (~prev, exp) => {
    let prepared = prepare(exp);
    let (same_elab, spent) = {
      let same_elab = same_elab_named(variant_name);
      clock ? clocked(same_elab) : (same_elab, ref(0.));
    };
    gc();
    let o =
      evaluate(
        ~worker,
        ~same_elab,
        ~prev=scratch ? IncrEval.empty : prev,
        prepared,
      );
    (o, spent^);
  };
  let (first, _) = run(~prev=IncrEval.empty, program);
  let rec go = (i, before, exp, prev) =>
    if (i < reps + warm_up) {
      let edited = next(~before, exp);
      let (o, spent) = run(~prev, edited);
      Printf.printf(
        "%s\n%!",
        Yojson.Safe.to_string(
          `Assoc([
            ("case", `String(name)),
            ("variant", `String(variant_name)),
            ("path", `String(worker ? "worker" : "direct")),
            ("rep", `Int(i - warm_up)),
            ("total_ms", `Float(o.total_ms)),
            ("pass_ms", `Float(o.pass_ms)),
            ("clock", `Bool(clock)),
            ("check_ms", `Float(spent)),
            ("entries", `Int(Id.Map.length(o.stream.entries))),
            ("nodes", `Int(List.length(IncrEval.visible_ids(o.stream)))),
          ]),
        ),
      );
      go(i + 1, exp, edited, o.state.incr_eval);
    };
  go(0, program, program, first.state.incr_eval);
};

/* Each documentation program, its last literal edited, and edited again */
let docs = (~variant_name, ~worker, ~reps, roots) =>
  List.iter(
    List.concat_map(roots, ~f=find_programs)
    |> List.filteri(~f=(i, _) => i mod shards == shard),
    ~f=path => {
      let line = fields =>
        Printf.printf(
          "%s\n%!",
          Yojson.Safe.to_string(
            `Assoc([
              ("case", `String(path)),
              ("variant", `String(variant_name)),
              ("path", `String(worker ? "worker" : "direct")),
              ...fields,
            ]),
          ),
        );
      switch (
        {
          let (exp, literals) =
            with_literals(Option.value_exn(read_segment(path)));
          let scratch = String.equal(variant_name, "scratch");
          let statics = ref(0);
          let run = (~prev, exp) => {
            let prepared = prepare(exp);
            statics := Id.Map.length(prepared.eval_info.statics);
            let same_elab = same_elab_named(variant_name);
            gc();
            evaluate(
              ~step_limit=5_000_000,
              ~worker,
              ~same_elab,
              ~prev=scratch ? IncrEval.empty : prev,
              prepared,
            );
          };
          let first = run(~prev=IncrEval.empty, exp);
          let rec go = (i, exp, prev) =>
            if (i < reps) {
              let edited =
                switch (List.last(literals)) {
                | Some(id) => bump_at(id, exp)
                | None => exp
                };
              let o = run(~prev, edited);
              line([
                ("rep", `Int(i)),
                ("total_ms", `Float(o.total_ms)),
                ("pass_ms", `Float(o.pass_ms)),
                ("entries", `Int(Id.Map.length(o.stream.entries))),
                ("statics", `Int(statics^)),
                ("steps", `Int(o.state.incr_eval.steps)),
              ]);
              go(i + 1, edited, o.state.incr_eval);
            };
          go(0, exp, first.state.incr_eval);
        }
      ) {
      | () => ()
      | exception exn =>
        line([("stopped", `String(clip(Exn.to_string(exn))))])
      };
    },
  );

/* What is held after each number of edits in a row of the 500 lets: with the
   last program and its cache, as they are held in use, and then without. */
let memory = (~name, ~variant_name, ~worker, ~edits) => {
  let { program, next } = case(name);
  let baseline = heap_used();
  let live = ref(Some((program, program, IncrEval.empty)));
  let step = i =>
    switch (live^) {
    | None => ()
    | Some((before, exp, prev)) =>
      let edited = i == 0 ? exp : next(~before, exp);
      let o =
        evaluate(
          ~worker,
          ~same_elab=same_elab_named(variant_name),
          ~prev,
          prepare(edited),
        );
      live := Some((exp, edited, o.state.incr_eval));
    };
  let report = (what, bytes) =>
    Printf.printf(
      "%s\n%!",
      Yojson.Safe.to_string(
        `Assoc([
          ("case", `String(name)),
          ("variant", `String(variant_name)),
          ("path", `String(worker ? "worker" : "direct")),
          ("held", `String(what)),
          ("mb", `Float((bytes -. baseline) /. 1048576.)),
        ]),
      ),
    );
  for (i in 0 to edits) {
    step(i);
    if (List.mem([1, 10, 25, 50, 75, edits], i, ~equal=Int.equal)) {
      report(Printf.sprintf("after %d", i), heap_used());
    };
  };
  live := None;
  report("without program and cache", heap_used());
};

/* --- The worker alone --- */

let request_file = (dir, i) =>
  Stdlib.Filename.concat(dir, Int.to_string(i));
/* The requests that the worker gets for these edits in a row, as encoded */
let record = (~name, ~edits, dir) => {
  let { program, next } = case(name);
  ignore(
    List.fold(
      List.range(0, edits + 1),
      ~init=(program, program, IncrEval.empty),
      ~f=((before, exp, prev), i) => {
        let edited = i == 0 ? exp : next(~before, exp);
        let { elab, eval_info } as prepared = prepare(edited);
        Out_channel.write_all(
          request_file(dir, i),
          ~data=
            WorkerServer.(
              MarshalEncoding.(
                (
                  (
                    encode_request(
                      ClientMessage.Evaluate({
                        request_id: i,
                        batch: [
                          (
                            "",
                            {
                              expr: elab,
                              eval_info_map: eval_info,
                              prev,
                            },
                          ),
                        ],
                      }),
                    ): request
                  )
                  |> Stdlib.Obj.magic: string
                )
              )
            ),
        );
        let o =
          evaluate(
            ~worker=true,
            ~same_elab=IncrEval.same_elab_of(Remembering),
            ~prev,
            prepared,
          );
        if (i == 1) {
          Printf.printf(
            "%s: %d expressions in the eval info, %d steps; the worker reuses from %d expressions or %d steps on\n",
            name,
            Id.Map.length(eval_info.statics),
            o.state.incr_eval.steps,
            2500,
            100_000,
          );
        };
        (exp, edited, o.state.incr_eval);
      },
    ),
  );
};

/* Those requests answered by a process that does nothing else */
let replay = (~name, ~variant_name, ~edits, ~report_memory, dir) => {
  let scratch = String.equal(variant_name, "scratch");
  let baseline = heap_used();
  for (i in 0 to edits) {
    let answer = () => {
      let (elab, eval_info, prev) =
        switch (
          WorkerServer.MarshalEncoding.decode_request(
            Stdlib.Obj.magic(In_channel.read_all(request_file(dir, i))),
          )
        ) {
        | Evaluate({ batch: [(_, { expr, eval_info_map, prev })], _ }) => (
            expr,
            eval_info_map,
            prev,
          )
        | Evaluate(_) => failwith("another request")
        };
      let (same_elab, spent) = clocked(same_elab_named(variant_name));
      gc();
      let o =
        evaluate(
          ~worker=false,
          ~same_elab,
          ~prev=scratch ? IncrEval.empty : prev,
          {
            elab,
            eval_info,
          },
        );
      (o.total_ms, o.pass_ms, spent^, Id.Map.length(o.stream.entries));
    };
    let (total_ms, pass_ms, check_ms, entries) = answer();
    let line = fields =>
      Printf.printf(
        "%s\n%!",
        Yojson.Safe.to_string(
          `Assoc([
            ("case", `String(name)),
            ("variant", `String(variant_name)),
            ("path", `String("alone")),
            ...fields,
          ]),
        ),
      );
    /* The first has no cache, and is followed by three to warm up. */
    line([
      ("rep", `Int(i - 1 - warm_up)),
      ("total_ms", `Float(total_ms)),
      ("pass_ms", `Float(pass_ms)),
      ("check_ms", `Float(check_ms)),
      ("entries", `Int(entries)),
      ("nodes", `Int(0)),
    ]);
    if (report_memory
        && List.mem([1, 10, 25, 50, 75, edits], i, ~equal=Int.equal)) {
      line([
        ("held", `String(Printf.sprintf("after %d", i))),
        ("mb", `Float((heap_used() -. baseline) /. 1048576.)),
        ("rep", `Int(-1)),
      ]);
    };
  };
};

let worker_of =
  fun
  | "worker" => true
  | "direct" => false
  | other => failwith("no path " ++ other);

let () =
  switch (List.tl_exn(Array.to_list(Stdlib.Sys.argv))) {
  | ["agree", "corpus", ...roots] =>
    agree(
      List.concat_map(roots, ~f=find_programs)
      |> List.map(~f=path => (path, () => read_program(path))),
      ~seed=1,
    )
  | ["agree", "generated", seed, n] =>
    let seed = Int.of_string(seed);
    agree(
      List.init(
        Int.of_string(n),
        ~f=i => {
          let program = () => {
            let st = Stdlib.Random.State.make([|seed, i, 7|]);
            Some(IncrTypes.parse(IncrTypes.gen_program(st)));
          };
          (Printf.sprintf("generated %d/%d", seed, i), program);
        },
      ),
      ~seed,
    );
  | ["record", name, edits, dir] =>
    record(~name, ~edits=Int.of_string(edits), dir)
  | ["replay", name, variant_name, edits, memory, dir] =>
    replay(
      ~name,
      ~variant_name,
      ~edits=Int.of_string(edits),
      ~report_memory=String.equal(memory, "memory"),
      dir,
    )
  /* each documentation program's requests, in a directory of its own */
  | ["record-docs", edits, dir, ...roots] =>
    List.iteri(List.concat_map(roots, ~f=find_programs), ~f=(i, path) =>
      if (i mod shards == shard) {
        record(
          ~name=path,
          ~edits=Int.of_string(edits),
          Stdlib.Filename.concat(dir, Int.to_string(i)),
        );
      }
    )
  | ["replay-docs", variant_name, edits, dir, count] =>
    List.iter(List.range(0, Int.of_string(count)), ~f=i =>
      if (i mod shards == shard) {
        replay(
          ~name=Int.to_string(i),
          ~variant_name,
          ~edits=Int.of_string(edits),
          ~report_memory=false,
          Stdlib.Filename.concat(dir, Int.to_string(i)),
        );
      }
    )
  | ["malformed"] => malformed_runs()
  | ["nodes", "malformed"] =>
    nodes(
      ~most=1000,
      List.map(malformed, ~f=text =>
        (
          text,
          () =>
            Option.map(ParsedCorpus.to_segment(~root=Exp, text), ~f=term_of),
        )
      ),
    )
  | ["nodes", "corpus", most, ...roots] =>
    nodes(
      ~most=Int.of_string(most),
      List.concat_map(roots, ~f=find_programs)
      |> List.map(~f=path => (path, () => read_program(path))),
    )
  | ["time", name, variant_name, path, reps, clock] =>
    time(
      ~name,
      ~variant_name,
      ~worker=worker_of(path),
      ~reps=Int.of_string(reps),
      ~clock=String.equal(clock, "clock"),
    )
  | ["docs", variant_name, path, reps, ...roots] =>
    docs(
      ~variant_name,
      ~worker=worker_of(path),
      ~reps=Int.of_string(reps),
      roots,
    )
  | ["memory", name, variant_name, path, edits] =>
    memory(
      ~name,
      ~variant_name,
      ~worker=worker_of(path),
      ~edits=Int.of_string(edits),
    )
  | _ => failwith("reuse_compare: see the top of its source")
  };
