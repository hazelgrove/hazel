/* The scaling check: fails when the work a stage does grows faster with the
   size of the program than it should. It looks at the growth rate only: a
   constant factor is for the budgets (Test_PerfBudgets) and the performance
   report. What it measures, how to read a failure and how to add a family:
   docs/performance.md, "Scaling benchmarks".

   run.js runs this, once for each family (scaling.bc.js [--verbose] FAMILY),
   with count_work.js loaded first. */

open Haz3lcore;
open Language;

/* --- Counting --- */

/* The work done since the last call (count_work.js). */
let take_work = EditorWork.take_work;

/* The result of RUN, and the work it did, along with any done since the last
   count: call skip_uncounted first unless one count follows another. Taking
   the counts is slow enough not to do it twice for each. */
let count = (run: unit => 'a): ('a, float) => {
  let result = run();
  (result, take_work());
};
let skip_uncounted = (): unit => ignore(take_work());

/* --- Stages --- */

type stage =
  /* text to zipper, as when a slide loads */
  | Parse
  /* zipper to term */
  | MakeTerm
  | Format
  | Jump(string)
  /* term to info map and elaboration */
  | Statics
  /* zipper to CachedSyntax */
  | Syntax
  /* a cold evaluation, recording the incremental cache as the worker does */
  | Eval
  /* one digit typed into the middle of a program the editor has open: the
     action, then statics and Editor.Update.calculate, which is what the
     editor recomputes (CodeWithStatics.Update.calculate) */
  | Edit
  /* evaluating the edited program with the cache of the evaluation before */
  | Reeval
  | ProbeValue
  | ProbeWidth(string)
  | ProbeSamples;

let stage_name = (stage: stage): string =>
  switch (stage) {
  | Parse => "parse"
  | MakeTerm => "make term"
  | Jump(name) => name
  | Format => "format"
  | Statics => "statics"
  | Syntax => "syntax"
  | Eval => "eval"
  | Edit => "edit"
  | Reeval => "re-eval"
  | ProbeValue => "parts at width 20"
  | ProbeWidth(kind) => "columns for " ++ kind
  | ProbeSamples => "samples at width 20"
  };

/* The exponent k a stage should have, work growing like n^k. */
let expected = (stage: stage): float =>
  switch (stage) {
  | Parse
  | MakeTerm
  | Format
  | Jump(_)
  | Statics
  | Syntax
  | Eval => 1.
  /* KNOWN EXCEPTION for every family. An edit should cost about the same
     whatever the size of the program (0, in #2771), but the editor redoes
     statics and the syntax cache for the whole program after each one. Lower
     this when it no longer does. */
  | Edit => 1.
  /* The evaluator goes through everything on the way to the edit again. */
  | Reeval
  | ProbeWidth(_)
  | ProbeSamples => 1.
  | ProbeValue => 0.
  };

/* Room above the expected exponent. n log n work, such as filling a map, fits
   as about n^1.25 at these sizes, and linear work that is small next to its
   fixed cost as up to n^1.4; quadratic work mostly fits as n^1.6 or more. */
let tolerance = 0.45;

/* --- Known exceptions --- */

/* Stages that already grew faster than they should when this check was added
   (2026-12-21), with what a CPU profile put it down to. Each is held to the
   exponent given here instead, and comes down as the stage improves: an entry
   a whole power higher than its stage needs fails the check (see `needed`).

   Hold a stage to the lowest whole power that passes, both in a plain build
   and in CI's, whose coverage counters shift the fits by up to 0.3; but hold
   exponential growth, which is no power, to about what it fits as, or a worse
   base could pass. An edit redoes the term, statics and the syntax cache, so
   it is held wherever one of those makes it grow too fast, under the same
   reason. */
type exception_ = {
  family: string,
  stage,
  exponent: float,
};
let known: list(exception_) = {
  let hold = (exponent, stage, families) =>
    List.map(
      family =>
        {
          family,
          stage,
          exponent,
        },
      families,
    );
  /* Every level of nesting goes through all the definition holds again:
     Statics' reuse_probe repairs the ctx of each info in it, and a let that
     calls itself takes two passes over it for its type alone. An edit runs
     statics again. */
  let nested = [
    "nested functions",
    "nested recursive",
    "nested shadowed",
    "nested labeled result",
    "nested labeled parameter",
    "nested annotated functions",
    "nested derivations",
  ];
  List.concat([
    /* M_i uses M_(i/2) for i > 0, so a changing range of modules is free
       in each remaining body. IncrEval.project reads all those names at
       each let to record exactly which bindings its cached result needs. */
    hold(2., Eval, ["modules beside each other"]),
    hold(2., Edit, nested),
    /* n scopes end, one in the other, and what is known of each module in them is
       written anew where a name that it has ends. */
    hold(2., Statics, ["modules in modules"]),
    hold(2., Edit, ["modules in modules"]),
    /* What is known of a module is one object for each that is in it, and all of
       them are gone through where it gets a name (Path.bind). */
    hold(2., Statics, ["module held twice", "hidden module held twice"]),
    /* Even before the call, each binding has the nested type of the
       preceding pairs. The call must not visit both copies recursively. */
    hold(2., Statics, ["shared tuple argument"]),
    /* The same where the function ends (Path.result), and an edit runs statics again. */
    hold(2., Statics, ["functor of two parameters holds twice"]),
    hold(2., Edit, ["functor of two parameters holds twice"]),
    /* The edit of nested signatures no longer doubles back through the
       signatures. Statics still repairs every inner context. */
    hold(2., Statics, ["nested signatures", ...nested]),
    /* The fast parser (menhirParser) has no derivations, so these are typed in a
       character at a time. */
    hold(2., Parse, ["nested derivations"]),
    /* The source has n² dots. The labels offered at them, and the shape
       of the product, are shared by all the uses of its name. */
    hold(
      2.,
      Statics,
      ["mutual entries", "mutual entries at arguments", "nested entries"],
    ),
    /* Each dot offers all n fields. The kinds at those dots used to
       open the recursive type again for every field. */
    hold(
      2.,
      Statics,
      ["circle of entries", "circle with growing arguments"],
    ),
    /* Statics judges the type at each level (Kinding.recursive_body), and there
       the head of `T..x` goes through every level around it. */
    hold(3., Statics, ["nested mistakes"]),
  ]);
};

/* Families of which only the statics is measured: poly placement; programs
   whose type hole holds an expression (the fast parser reads no type hole with
   an expression in it, so each program is typed in a character at a time, which
   takes far longer than what is measured; and it is statics alone that goes
   into a type hole); and those that are one type, and a use of it. */
let statics_only = [
  "poly placement",
  "nested type holes",
  "shared tuple argument",
  "doubled entries",
  "doubled entries, of a hole",
  "doubled entries, of a variable",
  "endless entries",
  "mutual entries",
  "mutual entries at arguments",
  "nested entries",
  "circle of entries",
  "circle with growing arguments",
  "nested mistakes",
  "nested mismatched members",
];

/* Families of which only the evaluation is measured: their text is as long at
   every size, and grows nothing but a value. */
let eval_only = ["growing list", "growing tree"];

/* --- Fitting --- */

/* The k for which work = a + b * n^k passes through the last three points,
   each at twice the size of the one before. Fitting the fixed cost a too is
   what lets small programs show their growth: it would otherwise hide it.
   Work that does not grow over the last doubling fits as 0. */
let exponent = (works: list(float)): option(float) =>
  switch (List.rev(works)) {
  | [w4, w2, w1, ...smaller] =>
    let flat = (a, b) => b -. a <= 0.01 *. a;
    let fit = (a, b, c) =>
      Float.log2(Float.max(c -. b, 1.) /. Float.max(b -. a, 1.));
    if (flat(w2, w4)) {
      Some(0.);
    } else {
      switch (smaller) {
      /* A flat preceding doubling makes the denominator unreliable.
         Fit the same curve at 4x spacing, keeping the last doubling
         as a lower bound in case growth only just started. Work does not
         fall as the program grows, so where a count does, it says how
         unsteady the counts are. An earlier rise within that says nothing
         either, and the last doubling is all there is to go by. */
      | [_, quarter, ..._] when flat(w1, w2) =>
        let last = Float.log2(w4 /. w2);
        let (_, unsteady) =
          List.fold_left(
            ((before, most), w) => (w, Float.max(most, before -. w)),
            (0., 0.),
            works,
          );
        Some(
          unsteady > 0. && w1 -. quarter <= unsteady
            ? last : Float.max(last, fit(quarter, w1, w4) /. 2.),
        );
      /* With a clear increase or fewer than five points use 2x spacing. */
      | _ => Some(fit(w1, w2, w4))
      };
    };
  | [_, _]
  | [_]
  | [] => None
  };

/* The exponent an entry of `known` needs to hold a stage to, when it holds it
   to HELD and the stage fits as K: HELD, less every whole power the stage has
   improved by, but no less than EXPECTED, which needs no entry. An entry above
   this is stale. Left alone, it would let the stage slip back unnoticed.
   Half the tolerance on top, so that a stage near the lower limit does not
   flip between needing its entry and having to lower it. */
let rec needed = (~expected: float, ~held: float, k: float): float => {
  let lower = Float.max(expected, held -. 1.);
  lower < held && k <= lower +. tolerance /. 2.
    ? needed(~expected, ~held=lower, k) : held;
};

/* --- Measuring --- */

let calculate = (~settings, ~is_edited, statics, model) =>
  Editor.Update.calculate(
    ~settings,
    ~autoprobe_mode=Off,
    ~is_edited,
    statics,
    Id.Map.empty,
    model,
  );

let update = (~settings, action: Action.t, statics, model) =>
  switch (
    Editor.Update.update(~settings, action, statics, Id.Map.empty, model)
  ) {
  | Ok(model) => model
  | Error(e) => failwith("scaling: " ++ Action.Failure.show(e))
  };

/* The position in TEXT right after the first SUB. */
let point_after = (~sub: string, text: string): Util.Point.t => {
  let len = String.length(sub);
  let rec find = i =>
    if (i + len > String.length(text)) {
      failwith("scaling: no \"" ++ sub ++ "\" to edit after");
    } else if (String.sub(text, i, len) == sub) {
      i + len;
    } else {
      find(i + 1);
    };
  let before = String.sub(text, 0, find(0));
  let lines = String.split_on_char('\n', before);
  let row = List.length(lines) - 1;
  Util.Point.mk(~row, ~col=String.length(List.nth(lines, row)));
};

/* The zipper with its caret at POINT, where a name or number ends. Straight
   there, as Move(Point(_)) walks: that took 2 s of the slowest family's 7. */
let with_caret_at =
    (point: Util.Point.t, measured: Measured.t, zipper: Zipper.t): Zipper.t => {
  let ends_there = (shards: Measured.Shards.t) =>
    switch (shards) {
    | [(_, { last, _ })] => Util.Point.equals(last, point)
    | []
    | [_, _, ..._] => false
    };
  let jumped = {
    open Util.OptUtil.Syntax;
    let* (id, _) =
      List.find_opt(
        ((_, shards)) => ends_there(shards),
        Measured.tile_positions(measured),
      );
    Move.jump_to_side_of_id(Right, zipper, id);
  };
  switch (jumped) {
  | Some(zipper) => zipper
  | None => failwith("scaling: nothing ends at the point to edit")
  };
};

/* The work of each stage on the family's program of size n, or of statics
   alone (`statics_only`). */
let measure_editor = (family: Families.t, n: int): list((stage, float)) => {
  let settings = {
    ...EditorWork.settings,
    probe_all: family.probed,
  };
  /* As for a program: what is dynamic (a result, a step) gets no probes. */
  let statics_of = EditorWork.statics(~settings, ~is_dynamic_term=false);
  let eval_info = (cached: CachedStatics.t) => {
    if (family.probed && Id.Map.is_empty(cached.targets)) {
      failwith("scaling: nothing is probed in " ++ family.name);
    };
    EvalInfo.of_info_map(
      ~probe_all=family.probed,
      ~targets=cached.targets,
      cached.info_map,
    );
  };
  let evaluate = (~prev=IncrEval.empty, eval_info, cached: CachedStatics.t) =>
    snd(
      Evaluator.evaluate(
        ~prev,
        ~eval_info,
        ~env=Builtins.env_init,
        cached.elaborated,
      ),
    );
  let text = family.text(n);
  skip_uncounted();
  let (zipper, parse) =
    count(() =>
      family.by_typing
        ? Parser.to_zipper(~root=Exp, text)
        : PersistentZipper.parse_text(~source="scaling", ~root=Exp, text)
    );
  let zipper = Option.get(zipper);
  let (parsed, make_term) =
    count(() => MakeTerm.from_zip_for_sem(zipper, ~root=Exp));
  /* EditorWork.statics makes the term again, which the memo table answers. */
  let ((cached, info), statics) =
    count(() => {
      let cached = statics_of(zipper);
      (cached, eval_info(cached));
    });
  if (List.mem(family.name, statics_only)) {
    if (family.name == "poly placement") {
      EditorWork.check_poly_placement(~leaves=32 * n, n, parsed.term);
    };
    [(Statics, statics)];
  } else {
    let (state, eval) = count(() => evaluate(info, cached));
    if (List.mem(family.name, eval_only)) {
      [(Eval, eval)];
    } else {
      let (syntax_cache, syntax) =
        count(() => EditorWork.syntax(zipper, cached));

      let caret = point_after(~sub=family.edit_after(n), text);
      let model: Editor.Model.t = {
        root: Exp,
        state: {
          zipper: with_caret_at(caret, syntax_cache.measured, zipper),
          col_target: None,
        },
        pending_edit: `Idle,
        sample_source: None,
        syntax: syntax_cache,
      };
      let model = calculate(~settings, ~is_edited=false, cached, model);
      skip_uncounted();
      let (edited, edit) =
        count(() => {
          let model = update(~settings, Insert("1"), cached, model);
          let statics = statics_of(model.state.zipper);
          ignore(calculate(~settings, ~is_edited=true, statics, model));
          statics;
        });
      let edited_info = eval_info(edited);
      skip_uncounted();
      let (_, reeval) =
        count(() => evaluate(~prev=state.incr_eval, edited_info, edited));
      [
        (Parse, parse),
        (MakeTerm, make_term),
        (Statics, statics),
        (Syntax, syntax),
        (Eval, eval),
        (Edit, edit),
        (Reeval, reeval),
      ];
    };
  };
};

/* Count just Menhir here. Loading a zipper would hide the cost of
   checking each operand under the cost of building the editor model. */
let measure = (family: Families.t, n: int) =>
  if (List.exists(
        (f: Families.t) => f.name == family.name,
        Families.menhir_only,
      )) {
    let text = family.text(n);
    skip_uncounted();
    /* Require a tree even though we keep only the count. A partially
       applied parser would otherwise count as a constant-time parse. */
    let (_, work): (MenhirParser.AST.exp, float) =
      count(() => FastParse.parse_program(text));
    [(Parse, work)];
  } else {
    measure_editor(family, n);
  };

/* --- Checking --- */

type row = {
  family: string,
  stage,
  /* n and the work at n, smallest first */
  points: list((int, float)),
};

let known_exponent = (family: string, stage: stage): option(float) =>
  List.find_opt(
    (e: exception_) => e.family == family && e.stage == stage,
    known,
  )
  |> Option.map((e: exception_) => e.exponent);

let limit = (family: string, stage: stage): float =>
  Option.value(known_exponent(family, stage), ~default=expected(stage))
  +. tolerance;

/* The smallest size measured. That makes five sizes for most families, more
   than the fit needs: the small ones are there for `runaway` to stop on. */
let smallest = (family: Families.t): int => max(1, family.largest / 16);

/* The exponent of the last doubling alone, which a fixed cost can only
   lower. */
let last_doubling = (row: row): option(float) =>
  switch (List.rev(row.points)) {
  | [(_, w2), (_, w1), ..._] => Some(Float.log2(w2 /. w1))
  | [_]
  | [] => None
  };

/* Growth so far past the limit that the next size could take hours, as the
   4^depth of #2603 would. */
let runaway = (row: row): bool =>
  Option.fold(
    ~none=false,
    ~some=k => k > limit(row.family, row.stage) +. 1.,
    last_doubling(row),
  );

let rec climb = (family: Families.t, n: int, rows: list(row)): list(row) =>
  if (n > family.largest || List.exists(runaway, rows)) {
    rows;
  } else {
    let works =
      try(measure(family, n)) {
      /* Wildcard on purpose, and re-raised: whatever went wrong (a stack
         overflow, most likely), say on which program. */
      | e =>
        Printf.eprintf("scaling: %s failed at n = %d\n%!", family.name, n);
        raise(e);
      };
    let rows =
      switch (rows) {
      | [] =>
        List.map(
          ((stage, work)) =>
            {
              family: family.name,
              stage,
              points: [(n, work)],
            },
          works,
        )
      | [_, ..._] =>
        List.map(
          row =>
            {
              ...row,
              points: row.points @ [(n, List.assoc(row.stage, works))],
            },
          rows,
        )
      };
    climb(family, 2 * n, rows);
  };

let fitted = (row: row): option(float) =>
  exponent(List.map(snd, row.points));

let show_exponent = (k: option(float)): string =>
  switch (k) {
  | Some(k) => Printf.sprintf("n^%.2f", k)
  | None => "(too few sizes to fit)"
  };

let show_points = (row: row): string => {
  let rec go = previous =>
    fun
    | [] => []
    | [(n, work), ...rest] => [
        Printf.sprintf(
          "      n = %-4d %12.0f%s",
          n,
          work,
          switch (previous) {
          | None => ""
          | Some(p) => Printf.sprintf("  x%.1f", work /. p)
          },
        ),
        ...go(Some(work), rest),
      ];
  String.concat("\n", go(None, row.points));
};

/* What is wrong with a row, if anything. */
let problem = (row: row): option(string) => {
  let limit = limit(row.family, row.stage);
  let k = fitted(row);
  /* A row with no fit belongs to a family another stage stopped early. */
  let over =
    runaway(row) || Option.fold(~none=false, ~some=k => k > limit, k);
  /* What the row's entry in `known` holds it to and what it needs, if that
     makes it stale. */
  let stale = {
    open Util.OptUtil.Syntax;
    let* held = known_exponent(row.family, row.stage);
    let* k = k;
    let needed = needed(~expected=expected(row.stage), ~held, k);
    needed < held ? Some((held, needed)) : None;
  };
  let report = (what: string, advice: string) =>
    Some(
      Printf.sprintf(
        "  %s, %s: %s\n%s\n      %s\n",
        row.family,
        stage_name(row.stage),
        what,
        show_points(row),
        advice,
      ),
    );
  if (over) {
    report(
      runaway(row)
        ? Printf.sprintf(
            "stopped early: work grew like %s over the last doubling, and its limit is n^%.2f",
            show_exponent(last_doubling(row)),
            limit,
          )
        : Printf.sprintf(
            "work grows like %s, over its limit of n^%.2f",
            show_exponent(k),
            limit,
          ),
      "Doubling the program should not multiply the work by this much.",
    );
  } else {
    switch (stale) {
    | None => None
    | Some((held, needed)) =>
      report(
        Printf.sprintf(
          "work now grows like %s, about a whole power or more below the n^%g it is held to",
          show_exponent(k),
          held,
        ),
        "An improvement: "
        ++ (
          needed <= expected(row.stage)
            ? "delete its entry from"
            : Printf.sprintf("hold it to %g instead in", needed)
        )
        ++ " `known` in bench/scaling/scaling.re.",
      )
    };
  };
};

let probe = "probe display";
let measure_row = (family, stage, sizes, measure) => {
  let rec next = (row, sizes) =>
    switch (sizes) {
    | [] => row
    | [n, ...rest] =>
      let row = {
        ...row,
        points: row.points @ [(n, measure(n))],
      };
      runaway(row) ? row : next(row, rest);
    };
  next(
    {
      family,
      stage,
      points: [],
    },
    sizes,
  );
};

/* Moving the caret from in x| to in |x leaves the list tile physically
   shared. MakeTerm should hit both caches without walking the list. */
let caret_work = n => {
  let text = "let x = " ++ EditorWork.items("[", "]", n) ++ " in x";
  let z = EditorWork.zipper_of(text);
  let make = (z, seg) => {
    ignore(MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp));
    ignore(MakeTerm.for_syntax(seg));
  };
  make(z, Zipper.unselect_and_zip(z));
  let moved = Option.get(Zipper.move(Util.Direction.Left, z));
  let seg = Zipper.unselect_and_zip(moved);
  skip_uncounted();
  snd(count(() => make(moved, seg)));
};

/* A proof step saves the place of x and uses it to find x again. Neither
   search should visit the tuple that follows it. */
let proof_work = n => {
  let (x, term) = {
    open IdTagged.FreshGrammar;
    let x = Exp.var("x");
    let rest = Exp.tuple(List.init(n, _ => Exp.var("x")));
    (x, Exp.tuple([x, rest]));
  };
  skip_uncounted();
  let (found, work) =
    count(() => ProofHacks.nth_exp(x, ProofHacks.exp_idx(x, term), term));
  if (!Id.equal(Exp.rep_id(x), Exp.rep_id(Option.get(found)))) {
    failwith("Proof step found a different occurrence");
  };
  work;
};

/* Unequal sizes rule out equal entries without scanning a common prefix. */
let unequal_context_work = n => {
  let entry = Ctx.LivelitEntry(List.hd(Livelit.livelits));
  let ctx = Ctx.of_entries(List.init(n, _ => entry));
  let longer = Ctx.extend(ctx, entry);
  skip_uncounted();
  let (same, work) = count(() => Ctx.same_entries(ctx, longer));
  if (same) {
    failwith("Different context sizes compared equal");
  };
  work;
};

let check_constant = (name, work) => {
  let small = work(50);
  let large = work(500);
  if (large > 2. *. small) {
    Printf.eprintf(
      "%s grew from %.0f blocks (50 items) to %.0f (500)\n",
      name,
      small,
      large,
    );
    exit(1);
  };
};

let tile = (sort, label, children) =>
  Piece.mk_tile(Form.classify_label(sort, label), children);
let token = (sort, token) => tile(sort, [token], []);
let space = () =>
  Piece.Secondary(Haz3lcore.Secondary.mk_space(Util.Id.mk()));

let read_work = text => {
  skip_uncounted();
  let (result, work) = count(() => Reassociate.read(~root=Exp, text));
  if (Option.is_some(result)) {
    failwith("Expected unfinished code");
  };
  work;
};

/* The families all run, so none is unfinished. Here every form waiting for
   its `=` or `in` used to be inspected for each subsequent token. */
let open_definitions = n => {
  let (form, sort) = Form.classify_label(Exp, ["let", "=", "in"]);
  let definition = _ => [
    Piece.Tile({
      id: Util.Id.mk(),
      form,
      sort,
      shards: [0],
      children: [],
    }),
    space(),
    token(Pat, "a"),
    space(),
  ];
  List.concat(List.init(n, definition));
};

/* A trailing open bracket measures the read without reassembly. Looking
   backwards for the definition at every `in` would revisit each inner module. */
let nested_members = n => {
  let rec nest = (n, body) =>
    if (n == 0) {
      body;
    } else {
      let binding =
        tile(
          Exp,
          ["let", "=", "in"],
          [[space(), token(Pat, "x"), space()], [space(), body, space()]],
        );
      nest(
        n - 1,
        tile(Exp, ["{", "}"], [[binding, space(), token(Exp, "x")]]),
      );
    };
  let (form, sort) = Form.classify_label(Exp, ["(", ")"]);
  let bracket =
    Piece.Tile({
      id: Util.Id.mk(),
      form,
      sort,
      shards: [0],
      children: [],
    });
  [nest(n, token(Exp, "1")), space(), token(Exp, "+"), space(), bracket];
};

/* Check coverage alone. In whole-program statics, other work can hide a
   quadratic walk. Each C_i occurs twice, and all the branches must share
   the same second column's table. */
let coverage_work = n => {
  let names = List.init(n, i => "C" ++ string_of_int(i));
  let arg = Some(Typ.temp(Atom(Bool)));
  let variant = c =>
    ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, arg);
  let sum = Typ.temp(Sum(List.map(variant, names)));
  let pair = Typ.temp(Prod([Unlabeled(sum), Unlabeled(sum)]));
  let arms =
    List.concat_map(
      c => {
        open Coverage.Constraint;
        let arm = b => Tuple([Ap(c, Some(b)), Ap(c, Some(Truth))]);
        [arm(true_), arm(false_)];
      },
      names,
    );
  skip_uncounted();
  snd(count(() => Coverage.check(arms, pair)));
};

/* Moving between a list and the next row must cost at most a linear
   pass in either direction. Keep the semantic and drawing work outside. */
let list_clicks = (~parse, ~sep, n) => {
  let text = EditorWork.items(~sep, "let xs = [", "] in\n1", n);
  let z = parse(text);
  let measured =
    Measured.of_segment(Zipper.zip(z), Id.Map.empty, Id.Map.empty);
  let click = (z, goal) => {
    skip_uncounted();
    let (result, work) = count(() => Move.to_point(~measured, ~goal, z));
    let z = Option.get(result);
    if (!Util.Point.equals(Zipper.Caret.point(measured, z), goal)) {
      failwith("List click missed its goal");
    };
    (z, work);
  };
  let outside = point_after(~sub="in\n1", text);
  if (!Util.Point.equals(Zipper.Caret.point(measured, z), outside)) {
    failwith("Expected the caret after the final 1");
  };
  let (inside, into) = click(z, point_after(~sub="[0", text));
  let (_, out) = click(inside, outside);
  (into, out);
};

let check_linear = (name, counts) => {
  let growth = exponent(counts);
  if (Option.fold(~none=true, ~some=k => k > 1. +. tolerance, growth)) {
    Printf.eprintf("%s: work grows like %s\n", name, show_exponent(growth));
    exit(1);
  };
};

let check_clicks = (~parse=EditorWork.zipper_of, ~sep, name) => {
  let clicks = List.map(list_clicks(~parse, ~sep), [32, 64, 128]);
  check_linear("Click into " ++ name, List.map(fst, clicks));
  check_linear("Click out of " ++ name, List.map(snd, clicks));
};

let check_read = (name, make, sizes) =>
  check_linear(
    "Reading " ++ name,
    List.map(n => read_work(make(n)), sizes),
  );

/* Checks the check: if V8 stopped counting loops, say, every stage would
   look cheap and nothing would ever fail; and a stale entry would go unseen if
   its rule were wrong. */
let self_test = () => {
  let fit = (work: int => unit) =>
    exponent(
      List.map(
        n => {
          skip_uncounted();
          snd(count(() => work(n)));
        },
        [64, 128, 256],
      ),
    );
  let linear = n =>
    for (_ in 1 to n) {
      ignore(Sys.opaque_identity(n));
    };
  let quadratic = n =>
    for (_ in 1 to n) {
      linear(n);
    };
  let near = (k, fit) =>
    Option.fold(~none=false, ~some=fit => Float.abs(fit -. k) < 0.1, fit);
  let (one, two) = (fit(linear), fit(quadratic));
  if (!near(1., one) || !near(2., two)) {
    Printf.eprintf(
      "scaling: the work counter is broken: a loop to n fits as %s, two nested as %s\n",
      show_exponent(one),
      show_exponent(two),
    );
    exit(2);
  };
  /* Stop on the first runaway doubling even if later counts would flatten. */
  let jump =
    measure_row(probe, ProbeValue, [1, 2, 4], n => n == 1 ? 100. : 800.);
  if (List.length(jump.points) != 2 || Option.is_none(problem(jump))) {
    prerr_endline("scaling: probe row missed a runaway doubling");
    exit(2);
  };
  /* A map lookup can vary by a few comparisons. A flat doubling
     between two small increases is no evidence of superlinear work. */
  List.iter(
    smallest => {
      let steady = exponent([smallest, 3840., 3950., 3948., 4024.]);
      if (!near(0., steady)) {
        failwith(
          "scaling: nearly constant work fitted as " ++ show_exponent(steady),
        );
      };
    },
    [3876., 3950., 3940.],
  );
  /* A fixed setup cost can also hide the first few doublings of n².
     The last doubling is above the noise band, the preceding one below. */
  if (!near(2., exponent([10001., 10004., 10016., 10064., 10256.]))) {
    failwith("scaling: lost quadratic growth under fixed work");
  };
  /* The last difference exceeds a signed JS integer in js_of_ocaml. */
  if (!near(2., exponent([250000000., 1000000000., 4000000000.]))) {
    failwith("scaling: lost quadratic growth above 2^31 blocks");
  };
  /* The rule for stale entries: held to, fitted, needed. */
  List.iter(
    ((held, k, want)) => {
      let got = needed(~expected=1., ~held, k);
      if (Float.abs(got -. want) > 0.01) {
        Printf.eprintf(
          "scaling: an entry held to %g whose stage fits as %g should need %g, not %g\n",
          held,
          k,
          want,
          got,
        );
        exit(2);
      };
    },
    [
      /* as slow as ever, or not a whole power better */
      (2., 1.5, 2.),
      (3., 2.6, 3.),
      (3.6, 3.56, 3.6),
      /* one power better, but still growing too fast */
      (3., 2.2, 2.),
      (3.6, 2.7, 2.6),
      /* fixed, from one power up and from two */
      (2., 1.2, 1.),
      (3., 1., 1.),
    ],
  );
};

/* Probe samples already are values. Grow the samples, the list behind
   one sample and the number of columns independently. Measure a redraw
   after the linked list's exact length is known. */
let probe_rows = () => {
  module E = IdTagged.FreshGrammar.Exp;
  let list = n =>
    E.list_lit(~ty=Typ.unsettled, List.init(n, i => E.int(i mod 10)));
  let show = (w, x) =>
    ignore(ProbeUtil.abbreviated_seg_of(ProjectorInfo.utility_shown, w, x));
  let row = (stage, sizes, prepare) =>
    measure_row(
      probe,
      stage,
      sizes,
      n => {
        let run = prepare(n);
        skip_uncounted();
        snd(count(run));
      },
    );
  let widths = (kind, sizes, data) => {
    show(20, data);
    row(ProbeWidth(kind), sizes, (n, ()) => show(n, data));
  };
  let samples = (kind, item) =>
    widths(
      kind,
      [20, 40, 80, 160, 320],
      E.list_lit(~ty=Typ.unsettled, List.init(400, item)),
    );

  [
    row(
      ProbeValue,
      [625, 1250, 2500, 5000, 10000],
      n => {
        let x = list(n);
        show(12, x);
        () => show(20, x);
      },
    ),
    widths("10000 numbers", [8, 16, 32, 64, 128], list(10000)),
    samples("400 strings", _ => E.string("Alexandria")),
    samples("400 records", i =>
      E.tuple_entries([
        E.labeled("id", E.int(i)),
        E.labeled("name", E.string("Alexandria")),
      ])
    ),
    row(
      ProbeSamples,
      [16, 32, 64, 128, 256],
      n => {
        let xs = List.init(n, i => E.tuple([E.int(i), E.bool(true)]));
        () => List.iter(show(20), xs);
      },
    ),
  ];
};

/* A gap is one secondary piece per space. Looking past it from each
   piece instead of just a sign used to cost the square of its length. */
let spaces = "spaces before an operator";
let comments = "standalone comments";
let format_work = seg => {
  skip_uncounted();
  let (_, work): (Segment.t, float) =
    count(() => PrettySegment.prettify(seg));
  work;
};

/* Start one token inside the list. Include collecting the IDs for
   Select All, as the editor does when it highlights the selection. */
let jumps = "actions on a long list";
let jump_rows = () => {
  let row = (name, start, action: Action.t) =>
    measure_row(
      jumps,
      Jump(name),
      [16, 32, 64],
      n => {
        let text =
          "[\n"
          ++ String.concat(
               ",\n",
               List.init(n, i => "  " ++ Families.lit(i)),
             )
          ++ "\n]";
        let seg = EditorWork.zipper_of(text) |> Zipper.unselect_and_zip;
        let z =
          Zipper.unzip(~direction=start, seg)
          |> Move.by_token(Util.Direction.toggle(start))
          |> Option.get;
        let syntax = CachedSyntax.init(z);
        skip_uncounted();
        let result = EditorWork.perform_one(~syntax, z, action);
        let ids =
          action == Select(All)
            ? Selection.selection_ids(result.selection) : [];
        let work = take_work();
        if (action == Select(All)
            && (List.length(ids) < n || ids != Segment.ids(seg))) {
          failwith("Select All missed part of the list");
        };
        work;
      },
    );
  [
    row("move to start", Right, Move(Start)),
    row("move to end", Left, Move(End)),
    row("select to start", Right, Select(Resize(Start))),
    row("select to end", Left, Select(Resize(End))),
    row("select all", Right, Select(All)),
  ];
};

let check = (~verbose: bool, name: string) => {
  let parsed = text => EditorWork.zipper_of(text) |> Zipper.unselect_and_zip;
  let rows =
    if (name == probe) {
      probe_rows();
    } else if (name == jumps) {
      jump_rows();
    } else if (name == spaces) {
      [
        measure_row(spaces, Format, [1000, 2000, 4000], n =>
          format_work(parsed("1" ++ String.make(n, ' ') ++ "+2"))
        ),
      ];
    } else if (name == comments) {
      /* Exercise both the empty item map and a missing semicolon. */
      let row = (label, parse, suffix) =>
        measure_row(label, Format, [500, 1000, 2000], n =>
          format_work(
            parse(String.concat("", List.init(n, _ => "# x #\n")) ++ suffix),
          )
        );
      [
        row(comments, parsed, "0"),
        row(
          "comments before a module",
          text => Option.get(Parser.to_segment(~root=Exp, text)),
          "module M = { let x = 1\nlet y = 2 } in 0",
        ),
      ];
    } else {
      let family =
        switch (
          List.find_opt((f: Families.t) => f.name == name, Families.all)
        ) {
        | Some(family) => family
        | None =>
          Printf.eprintf("scaling: no family named \"%s\"\n", name);
          exit(2);
        };
      /* What the pipeline sets up on first use (the builtins' context, say)
         should not count towards the smallest size. */
      ignore(measure(family, 2));
      climb(family, smallest(family), []);
    };
  if (verbose) {
    List.iter(
      row =>
        Printf.printf(
          "  %s, %s: %s (limit n^%.2f)\n%s\n",
          row.family,
          stage_name(row.stage),
          show_exponent(fitted(row)),
          limit(row.family, row.stage),
          show_points(row),
        ),
      rows,
    );
  };
  switch (List.filter_map(problem, rows)) {
  | [] => ()
  | [_, ..._] as problems =>
    print_string(String.concat("", problems));
    exit(1);
  };
};

/* A definition per line, either inside one module or in an in-chain.
   The digit leaves the program finished. The next two keys open a
   call and edit its argument while the closing parenthesis is missing. */
let completion_program = (shape, n) =>
  switch (shape) {
  | "chain" => Families.module_chain(n - 1)
  | "members" =>
    "module M = {\n"
    ++ String.concat(
         ";\n",
         List.init(n - 2, i =>
           Printf.sprintf("  let x%d = %s", i, Families.lit(i))
         ),
       )
    ++ "\n} in M.x0"
  | _ => failwith("expected chain or members")
  };

/* Measure one real editor update, its preview, the semantic parse
   and the syntax refresh, with no type checking or evaluation. */
let completion_key = (shape, n, model, key) => {
  let settings = EditorWork.settings;
  let st = CachedStatics.empty;
  skip_uncounted();
  let (model, action) =
    count(() => update(~settings, Insert(key), st, model));
  let z = model.state.zipper;
  let (preview, chips) =
    count(() => CanonicalCompletion.for_editor(MakeTerm.semantic_source(z)));
  let (_, read) = count(() => MakeTerm.from_zip_for_sem(z, ~root=Exp));
  let (model, syntax) =
    count(() => calculate(~settings, ~is_edited=true, st, model));
  Printf.printf(
    "%s %d %s %.0f %.0f %.0f %.0f %d\n%!",
    shape,
    n,
    key,
    action,
    chips,
    read,
    syntax,
    List.length(preview.shard_records),
  );
  model;
};

let completion_counts = (shape, n) => {
  let text = completion_program(shape, n);
  let z = EditorWork.zipper_of(text);
  let syntax = CachedSyntax.init(z);
  let point = point_after(~sub=Families.middle_lit(n), text);
  let z = with_caret_at(point, syntax.measured, z);
  let model = Editor.Model.mk(~root=Exp, z);
  ignore(CanonicalCompletion.for_editor(MakeTerm.semantic_source(z)));
  ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
  print_endline("shape lines key action preview semantic syntax records");
  ignore(List.fold_left(completion_key(shape, n), model, ["1", "(", "2"]));
};

/* Isolate export collection and assigning each pattern its expected
   type. A module now has a signature and no intermediate tuple of lets. */
let export_work = (~signed, n) => {
  module F = IdTagged.FreshGrammar;
  let name = i => "x" ++ string_of_int(i);
  let items =
    List.init(n, i => F.Mod.mod_let(F.Pat.var(name(i)), F.Exp.int(i)));
  let members = List.init(n, i => Sig.Val(name(i), F.Typ.int()));
  let ctx = Builtins.ctx_init(Some(Int));
  let collect = () => {
    let by_item = ModuleHelpers.exported_names(items);
    let lookup = Sig.find_value(signed ? members : []);
    List.concat_map(
      ((item, exports: ModuleHelpers.exported)) =>
        if (signed) {
          let expected =
            List.map(
              ((x, label)) => Sig.Val(x, Option.get(lookup(label))),
              exports.values,
            );
          let exp =
            ModuleHelpers.expected_pat_type(
              ~ctx,
              expected,
              Option.get(Mod.binder(item)),
            );
          Option.get(exp).names;
        } else {
          List.map(fst, exports.values);
        },
      by_item,
    );
  };
  skip_uncounted();
  let (exports, work) = count(collect);
  if (List.length(exports) != n) {
    Printf.eprintf(
      "exported_names (n=%d): expected %d exports, got %d\n",
      n,
      n,
      List.length(exports),
    );
    exit(1);
  };
  work;
};

/* Switching Auto Probe from Off to All changes a probe on each line.
   Count only the second check, including the cost of indexing the change. */
let probe_refresh_work = n => {
  let line = i => Printf.sprintf("let x%d = 1 in\n", i);
  let z =
    EditorWork.zipper_of(String.concat("", List.init(n, line)) ++ "0");
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let ctx = Builtins.ctx_init(Some(Int));
  let (info_map, _, previous) =
    Statics.incremental(~previous=None, ctx, term);
  let z =
    AutoProbePerform.update_autoprobe(
      ~mode=All,
      ~syntax=CachedSyntax.init(z),
      ~info_map,
      z,
    );
  let probe_ids = CachedStatics.probe_ids_of_zipper(z);
  if (Id.Map.length(probe_ids) < n) {
    failwith("expected a probe on each definition");
  };
  skip_uncounted();
  snd(
    count(() =>
      Statics.incremental(~previous=Some(previous), ~probe_ids, ctx, term)
    ),
  );
};

/* Check after a real key. Each engine gets the same starting process,
   same zipper and edits, and its own type memos. Parsing, movement and
   assertions are outside the counters. */
let check_text = (shape, n, i) => {
  let name = Printf.sprintf("x%d", i);
  switch (shape) {
  | "let" => (
      EditorWork.let_chain(n),
      i == 0 ? "x0 = 0" : Printf.sprintf("%s = x%d + 1", name, i - 1),
    )
  | "module" =>
    let members =
      List.init(n, k => Printf.sprintf("let x%d = 1", k))
      |> String.concat(";\n");
    (
      Printf.sprintf("module M = {\n%s\n} in M.x%d", members, n - 1),
      name ++ " = 1",
    );
  | "function" => (Families.function_chain(n), Families.lit(i))
  | _ => invalid_arg(shape)
  };
};

let check_key = (engine, shape, n, side) => {
  let (text, sub) = check_text(shape, n, side == "first" ? 0 : n - 1);
  let z = EditorWork.zipper_of(text);
  let z =
    with_caret_at(
      point_after(~sub, text),
      CachedSyntax.init(z).measured,
      z,
    );
  let ctx = Builtins.ctx_init(Some(Int));
  let check = (previous, z) => {
    let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
    skip_uncounted();
    let ((m, _, cache), work) =
      count(() =>
        switch (engine) {
        | "reuse" =>
          let (m, elab, cache) = Statics.incremental(~previous, ctx, term);
          (m, elab, Some(cache));
        | "whole" =>
          let (m, elab) = Statics.whole(ctx, term);
          (m, elab, None);
        | _ => invalid_arg(engine)
        }
      );
    if (!Id.Map.is_empty(m) && Statics.Map.error_ids(m) == []) {
      Printf.printf("%.0f\n%!", work);
    } else {
      failwith("expected a well typed program");
    };
    cache;
  };
  let source = z =>
    Printer.of_segment(
      ~holes="?",
      ~refractors=[],
      MakeTerm.semantic_source(z),
    );
  let start_length = String.length(source(z));
  let next = ((z, previous), (key, digits)) => {
    let after = EditorWork.perform(z, [key]);
    let edited = source(after);
    if (String.length(edited) != start_length + String.length(digits)) {
      failwith("unexpected edit length");
    };
    ignore(point_after(~sub=sub ++ digits, edited));
    (after, check(previous, after));
  };
  /* A cut on one key must not charge the next key for rebuilding the
     discarded suffix. Measure each successor against its own whole check. */
  let keys: list((Action.t, string)) = [
    (Insert("2"), "2"),
    (Insert("3"), "23"),
    (Destruct(Local(Left, ByChar)), "2"),
  ];
  ignore(List.fold_left(next, (z, check(None, z)), keys));
};

let () =
  switch (List.tl(Array.to_list(Sys.argv))) {
  | ["--key", engine, shape, n, side] =>
    check_key(engine, shape, int_of_string(n), side)
  | [("--typing" | "--actions") as mode, shape, n] =>
    let (target, program) =
      EditorWork.drawing_program(
        ~brackets=String.equal(mode, "--actions"),
        shape,
        int_of_string(n),
      );
    print_endline(target);
    print_string(program);
  | ["--completion", shape, n] => completion_counts(shape, int_of_string(n))
  | ["--coverage", n] =>
    Printf.printf("%s %.0f\n", n, coverage_work(int_of_string(n)))
  | ["--list"] =>
    self_test();
    /* The graph module must take the batch path. Typing its characters
       one at a time can still reproduce the text verbatim (Test_FastParse). */
    skip_uncounted();
    let (segment, blocks) =
      count(() => FastParse.of_text(~root=Exp, EditorWork.graph_module));
    if (Option.is_none(segment)) {
      failwith("FastParse rejected the graph module");
    };
    let budget = 380000.;
    if (blocks > budget || blocks < 0.75 *. budget) {
      Printf.eprintf(
        "FastParse: graph module took %.0f blocks (budget %.0f). Check for a regression or lower a stale budget.\n",
        blocks,
        budget,
      );
      exit(1);
    };
    check_constant("Comparing unequal context sizes", unequal_context_work);
    check_constant("Caret move: MakeTerm", caret_work);
    check_clicks(~sep=", ", "single-line list");
    check_clicks(~sep=",\n", "list with one number per line");
    /* The typing parser puts implicit holes between adjacent commas. */
    check_clicks(
      ~parse=text => Option.get(Parser.to_zipper(~root=Exp, text)),
      ~sep=", , ",
      "list with missing entries",
    );
    /* For four times the input allow 4^1.5 for the set of exports.
       With a signature most work is linear, so even a quadratic scan
       of remaining labels can hide under that limit. */
    List.iter(
      ((label, signed, limit)) => {
        let small = export_work(~signed, 32);
        let large = export_work(~signed, 128);
        if (large > limit *. small) {
          Printf.eprintf(
            "%s: grew from %.0f blocks (32 items) to %.0f (128)\n",
            label,
            small,
            large,
          );
          exit(1);
        };
      },
      [("exported_names", false, 8.), ("pattern expectations", true, 5.)],
    );
    let small = probe_refresh_work(128);
    let large = probe_refresh_work(512);
    if (large > 6. *. small) {
      Printf.eprintf(
        "Auto Probe grew from %.0f blocks (128 bindings) to %.0f (512)\n",
        small,
        large,
      );
      exit(1);
    };
    check_constant("Finding the first occurrence in a proof", proof_work);
    check_linear(
      "Checking pairs of constructors",
      List.map(coverage_work, [64, 128, 256]),
    );
    check_read(
      "unfinished definitions",
      open_definitions,
      [512, 1024, 2048],
    );
    check_read("nested module expressions", nested_members, [128, 256, 512]);
    print_endline(probe);
    print_endline(spaces);
    print_endline(jumps);
    print_endline(comments);
    List.iter((f: Families.t) => print_endline(f.name), Families.all);
  | ["--verbose", name] => check(~verbose=true, name)
  | [name] => check(~verbose=false, name)
  | []
  | [_, _, ..._] =>
    prerr_endline(
      "usage: scaling.bc.js --list | --completion SHAPE LINES | (--typing | --actions) SHAPE LINES | --coverage N | [--verbose] FAMILY",
    );
    exit(2);
  };
