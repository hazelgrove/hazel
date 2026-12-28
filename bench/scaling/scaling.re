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
let take_work = (): int =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

/* The result of RUN, and the work it did, along with any done since the last
   count: call skip_uncounted first unless one count follows another. Taking
   the counts is slow enough not to do it twice for each. */
let count = (run: unit => 'a): ('a, int) => {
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
  | Bindings
  /* evaluating the edited program with the cache of the evaluation before */
  | Reeval
  | ProbeValue
  | ProbeWidth(string)
  | ProbeSamples
  | SelectAll
  | Pending
  | Indent
  | Format
  | Parent
  | NextToken
  | Caret
  | Stream
  /* an edit with a `(`, which leaves an item unfinished: the action, then
     the term, for which that item is completed */
  | Unfinished;

let stage_name = (stage: stage): string =>
  switch (stage) {
  | Parse => "parse"
  | MakeTerm => "make term"
  | Statics => "statics"
  | Syntax => "syntax"
  | Eval => "eval"
  | Edit => "edit"
  | Bindings => "binding analyses per key"
  | Reeval => "re-eval"
  | SelectAll => "select all"
  | Pending => "pending"
  | Indent => "indent"
  | Format => "format"
  | Parent => "parent shards"
  | NextToken => "next token"
  | Caret => "local moves"
  | Stream => "stream"
  | Unfinished => "unfinished"
  | ProbeValue => "parts at width 20"
  | ProbeWidth(kind) => "columns for " ++ kind
  | ProbeSamples => "samples at width 20"
  };

/* The exponent k a stage should have, work growing like n^k. */
let expected = (stage: stage): float =>
  switch (stage) {
  | Bindings => 0.
  | Parse
  | MakeTerm
  | Statics
  | Syntax
  | SelectAll
  | Pending
  | Indent
  | Format
  | Parent
  | NextToken
  | Caret
  | Stream
  | Eval => 1.
  /* KNOWN EXCEPTION for every family. An edit should cost about the same
     whatever the size of the program (0, in #2771), but the editor redoes
     statics and the syntax cache for the whole program after each one. Lower
     this when it no longer does. The same goes for the action and the term
     after a key that leaves an item unfinished. */
  | Edit
  | Unfinished => 1.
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
    "nested signatures",
    "nested derivations",
  ];
  List.concat([
    /* A member is looked for among all of its signature's, for each item and
       at each use (Sig.find_value). A use `M.x` also reads the whole signature
       through the path `M`, though it takes one member from it
       (Typ.sig_members), and each name of a member's type is looked for among
       the members before it (Typ.resolved_items). */
    hold(2., Statics, ["module members"]),
    /* Editing reassembles the signature. With coverage counters it
       still exceeds the ordinary limit, even at 64 members. */
    hold(2., Edit, ["module members"]),
    /* M_i.T is a path to M_{i-1}.T, and so on to the first: to compare it,
       all of them are gone through (Typ.weak_head_normalize). */
    hold(2., Statics, ["module type chain"]),
    /* Edits inside nested signatures reuse the enclosing definitions. */
    hold(
      2.,
      Edit,
      List.filter(name => !String.equal(name, "nested signatures"), nested),
    ),
    hold(2., Statics, nested),
    /* A let looks for its names in all its definition holds, and so does
       resolving the names in a type (Typ.resolve_vars). */
    hold(2., Statics, ["nested type holes"]),
    /* The fast parser (menhirParser) has no derivations, so these are typed in a
       character at a time. */
    hold(2., Parse, ["nested derivations"]),
    /* Each T_i is looked up through the whole chain of aliases before it. */
    hold(2., Statics, ["type chain"]),
    /* Two proof types are compared by the whole expressions in them, at each
       level again: Equality remembers no type that holds an expression. */
    hold(1.5, Statics, ["nested proof types"]),
    /* Checking a match for exhaustive and redundant rules goes through all of
       them for each constructor (Coverage.check_matrix). */
    hold(2., Statics, ["sum type"]),
  ]);
};

/* Families of which only the statics is measured. The fast parser reads no
   type hole with an expression in it, so each program is typed in a character at a time,
   which takes far longer than what is measured; and it is statics alone that
   goes into a type hole. The last is there for statics; nesting is measured at
   the other stages by the other nested families. */
let statics_only = [
  "nested type holes",
  "nested proof types with types",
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
let exponent = (works: list(int)): option(float) =>
  switch (List.rev(works)) {
  | [w4, w2, w1, ..._] =>
    let (late, early) = (float_of_int(w4 - w2), float_of_int(w2 - w1));
    Some(
      late <= 0.01 *. float_of_int(w2)
        ? 0. : Float.log2(late /. Float.max(early, 1.)),
    );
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
    ~run=Unsettled,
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
        ((id, _)) =>
          switch (Measured.find_shards_by_id(id, measured)) {
          | Some(shards) => ends_there(shards)
          | None => false
          },
        Id.Map.to_alist(Lazy.force(measured.chunk_of_id)),
      );
    Move.jump_to_side_of_id(Right, zipper, id);
  };
  switch (jumped) {
  | Some(zipper) => zipper
  | None => failwith("scaling: nothing ends at the point to edit")
  };
};

/* Each size must select the whole program, including every binding
   or element. A list with one number per line exercises line breaks. */
let count_selection = (n, z) => {
  skip_uncounted();
  let (ids, work) =
    count(() => Selection.selection_ids(Select.all(z).selection));
  if (List.length(ids) < n
      || !List.equal(Id.equal, ids, Segment.ids(Zipper.zip(z)))) {
    failwith("scaling: Select All missed part of the program");
  };
  work;
};

let type_declarations = (): int =>
  Js_of_ocaml.Js.Unsafe.js_expr("globalThis.typeDeclarations");

/* Every alias has to be read once, then kept when just a digit changes.
   Counting the cold calls guards against a renamed or dead hook. */
let check_declarations = (~cold, name, n) =>
  switch (name) {
  | "type chain"
  | "module type chain" =>
    let calls = type_declarations();
    let expected = cold ? n : 0;
    if (calls != expected) {
      failwith(
        Printf.sprintf(
          "expected %d type declarations, saw %d",
          expected,
          calls,
        ),
      );
    };
  | _ => ()
  };

/* When the uses stay the same, neither half of a value binding needs
   repeating. A module still assembles its members on every walk. */
let check_bindings = (limit, ~finish_limit=?, ~containers=false, ()) => {
  let analyses: int =
    Js_of_ocaml.Js.Unsafe.js_expr("globalThis.bindingCalls");
  let finishes: int = Js_of_ocaml.Js.Unsafe.js_expr("globalThis.finishes");
  let finish_limit = Option.value(~default=limit, finish_limit);
  let fits = (limit, calls) =>
    containers ? calls >= 1 && calls <= limit : calls == limit;
  if (!fits(limit, analyses) || !fits(finish_limit, finishes)) {
    failwith(
      Printf.sprintf(
        "expected %s%d analyses and %d finishes per edit, saw %d analyses and %d finishes",
        containers ? "at most " : "",
        limit,
        finish_limit,
        analyses,
        finishes,
      ),
    );
  };
  analyses;
};

/* The work of each stage on the family's program of size n, or of statics
   alone (`statics_only`). */
let measure =
    (~warmup=false, family: Families.t, n: int): list((stage, int)) => {
  let settings = {
    ...EditorWork.settings,
    probe_all: family.probed,
  };
  /* As for a program: what is dynamic (a result, a step) gets no probes. */
  let statics_of = (~previous=CachedStatics.empty, z) =>
    CachedStatics.init(
      ~previous,
      ~settings,
      ~is_dynamic_term=false,
      ~stitch=Fun.id,
      ~root=Exp,
      z,
    );
  let eval_info = (cached: CachedStatics.t) => {
    if (family.probed && Id.Map.is_empty(cached.targets)) {
      failwith("scaling: nothing is probed in " ++ family.name);
    };
    EvalInfo.of_info_map(
      ~probe_all=family.probed,
      ~targets=cached.targets,
      ~pinned=None,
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
  /* PersistentZipper can recover a failed load by typing. Then the
     two module benchmarks would measure the same path again. */
  if (family.name == "loaded module" || family.name == "typed module") {
    let loads: int = Js_of_ocaml.Js.Unsafe.js_expr("globalThis.loadCalls");
    let fallbacks: int =
      Js_of_ocaml.Js.Unsafe.js_expr("globalThis.loadFallbacks");
    let expected = family.name == "loaded module" ? 1 : 0;
    if (loads != expected || fallbacks != 0) {
      failwith(
        Printf.sprintf(
          "%s expected %d load calls without fallback, saw %d calls and %d fallbacks",
          family.name,
          expected,
          loads,
          fallbacks,
        ),
      );
    };
  };
  let zipper = Option.get(zipper);
  let (_, make_term) =
    count(() => MakeTerm.from_zip_for_sem(zipper, ~root=Exp));
  /* EditorWork.statics makes the term again, which the memo table answers. */
  let ((cached, info), statics) =
    count(() => {
      let cached = statics_of(zipper);
      (cached, eval_info(cached));
    });
  check_declarations(~cold=true, family.name, n);
  let edit_once = () => {
    let (syntax_cache, syntax) =
      count(() => EditorWork.syntax(zipper, cached));

    let caret = point_after(~sub=family.edit_after(n), text);
    let model: Editor.Model.t = {
      awaiting_offer: false,
      root: Exp,
      state: {
        zipper: with_caret_at(caret, syntax_cache.measured, zipper),
        col_target: None,
      },
      syntax: syntax_cache,
    };
    let model = calculate(~settings, ~is_edited=false, cached, model);
    skip_uncounted();
    let (_, unfinished) =
      count(() => {
        let model = update(~settings, Insert("("), cached, model);
        MakeTerm.from_zip_for_sem(model.state.zipper, ~root=Exp);
      });
    let (edited, edit) =
      count(() => {
        let model = update(~settings, Insert("1"), cached, model);
        let statics = statics_of(~previous=cached, model.state.zipper);
        ignore(calculate(~settings, ~is_edited=true, statics, model));
        statics;
      });
    (syntax, model, unfinished, edited, edit);
  };
  if (List.mem(family.name, statics_only)) {
    [(Statics, statics)];
  } else if (family.name == "live names") {
    /* The editor changes y0's definition from x0 to x01. Every x
       pattern records the uses in its scope, and loses the use of
       x0. Only y0 needs its definition checked. Leave evaluation out
       because it projects its own reuse map onto each live name. */
    let (_, _, _, edited, edit) = edit_once();
    if (!warmup) {
      ignore(check_bindings(1, ~finish_limit=n + 1, ()));
      let x0 =
        switch (cached.term.term) {
        | Let(p, _, _) => Pat.rep_id(p)
        | _ => failwith("scaling: missing x0")
        };
      let first = Id.equal(x0);
      if (List.exists(first, cached.warning_ids)
          || !List.exists(first, edited.warning_ids)
          || !
               List.equal(
                 Id.equal,
                 cached.warning_ids,
                 List.filter(id => !first(id), edited.warning_ids),
               )) {
        failwith("scaling: only x0 should become unused");
      };
    };
    [(Statics, statics), (Edit, edit)];
  } else {
    let (state, eval) = count(() => evaluate(info, cached));
    if (List.mem(family.name, eval_only)) {
      [(Eval, eval)];
    } else {
      let (syntax, model, unfinished, edited, edit) = edit_once();
      /* Only the throwaway warmup also types completion templates. */
      let bindings =
        if (warmup) {
          [];
        } else {
          check_declarations(~cold=false, family.name, n);
          switch (family.name) {
          | "let chain"
          | "type chain"
          | "probed let chain" => [(Bindings, check_bindings(1, ()))]
          | "typed module"
          | "loaded module"
          | "module members" => [(Bindings, check_bindings(2, ()))]
          | "module type chain" =>
            ignore(check_bindings(n + 1, ~containers=true, ()));
            [];
          | _ => []
          };
        };
      let edited_info = eval_info(edited);
      skip_uncounted();
      let (_, reeval) =
        count(() => evaluate(~prev=state.incr_eval, edited_info, edited));
      /* Page actions the editor and evaluator stages above don't include.
         The let chain grows both in depth and in number of lines. */
      let page =
        if (family.name == "let chain") {
          let select_all = count_selection(n, model.state.zipper);
          skip_uncounted();
          let (ids, pending) =
            count(() => EvalWorklist.pending_ids(cached.info_map));
          /* Enough lines for the work at line breaks to stand out from
             walking inside the tiles. Use the same pass as PrettySegment. */
          let lines =
            EditorWork.let_chain(4 * n) |> EditorWork.zipper_of |> Zipper.zip;
          skip_uncounted();
          let (_, indent) =
            count(() =>
              Indentation.fix_indentation_in_segment(Id.Map.empty, lines)
            );
          /* Stay within one definition. A local step should not have
             to read the other definitions to find holes to jump to. */
          let (_, caret) =
            count(() => {
              for (_i in 1 to n) {
                ignore(
                  update(
                    ~settings,
                    Move(Local(Left, ByChar)),
                    cached,
                    model,
                  ),
                );
              }
            });
          let (left, stream) =
            count(() =>
              EvalWorklist.remove_streamed_ids(
                ~finished=IncrEval.empty_outbox,
                {
                  ...IncrEval.empty_outbox,
                  completed: state.incr_eval,
                },
                ids,
              )
            );
          /* At least one leaf per binding must wait, then none. */
          if (Id.Map.length(ids) < n || !Id.Map.is_empty(left)) {
            failwith(
              "scaling: the let chain must go from pending to complete",
            );
          };
          [
            (SelectAll, select_all),
            (Pending, pending),
            (Indent, indent),
            (Caret, caret),
            (Stream, stream),
          ];
        } else if (family.name == "list") {
          /* The result editor formats the whole value. Use enough commas
             that repeated scans stand out from constructing the output. */
          let items =
            family.text(16 * n) |> EditorWork.zipper_of |> Zipper.zip;
          skip_uncounted();
          let (_, format) =
            count(() => PrettySegment.prettify(~root=Exp, items));
          /* Each token step tries to rejoin parent shards. The parent
             already has both brackets, regardless of the list length. */
          let { siblings, ancestors }: Relatives.t =
            model.state.zipper.relatives;
          let parent = Ancestors.parent(ancestors) |> Option.get;
          skip_uncounted();
          let (_, parent_work) =
            count(() => {
              for (_i in 1 to n) {
                ignore(Relatives.absorb(parent, siblings));
              }
            });
          /* Looking right should not inspect the growing prefix on the
             left of the caret. */
          let (_, next) =
            count(() => {
              for (_i in 1 to n) {
                ignore(Zipper.Caret.nhbr_max_idx(Right, model.state.zipper));
              }
            });
          let lines =
            EditorWork.definition(Elements, 16 * n) |> EditorWork.zipper_of;
          let select_all = count_selection(16 * n, lines);
          [
            (Format, format),
            (Parent, parent_work),
            (NextToken, next),
            (SelectAll, select_all),
          ];
        } else {
          [];
        };
      page
      @ [
        (Parse, parse),
        (MakeTerm, make_term),
        (Statics, statics),
        (Syntax, syntax),
        (Eval, eval),
        (Edit, edit),
        (Reeval, reeval),
        (Unfinished, unfinished),
        ...bindings,
      ];
    };
  };
};

/* --- Checking --- */

type row = {
  family: string,
  stage,
  /* n and the work at n, smallest first */
  points: list((int, int)),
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
  | [(_, w2), (_, w1), ..._] =>
    Some(Float.log2(float_of_int(w2) /. float_of_int(w1)))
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
          "      n = %-4d %12d%s",
          n,
          work,
          switch (previous) {
          | None => ""
          | Some(p) =>
            Printf.sprintf("  x%.1f", float_of_int(work) /. float_of_int(p))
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
let probe = "probe display";
let probe_rows = () => {
  module E = IdTagged.FreshGrammar.Exp;
  let list = n =>
    E.list_lit(~ty=Typ.unsettled, List.init(n, i => E.int(i mod 10)));
  let show = (w, x) =>
    ignore(ProbeUtil.abbreviated_seg_of(ProjectorInfo.utility_shown, w, x));
  let row = (stage, sizes, prepare) => {
    let points =
      List.map(
        n => {
          let run = prepare(n);
          skip_uncounted();
          (n, snd(count(run)));
        },
        sizes,
      );
    {
      family: probe,
      stage,
      points,
    };
  };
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

let check = (~verbose: bool, name: string) => {
  let rows =
    if (name == probe) {
      probe_rows();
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
      ignore(measure(~warmup=true, family, 2));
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

let definition_named = name =>
  List.find(s => EditorWork.name(s) == name, EditorWork.definitions);

/* Split the normal digit edit at the points where the editor can yield.
   Like the UI with deferred statics, draw with the old information first.
   Prime completion on the original program so all three positions
   have a warm source. */
let definition_counts = (n, name) => {
  let shape = definition_named(name);
  /* The first insert initializes completion's examples. Include that
     cost in none of the positions, even if the first literal is in an
     expression and the program ends at a different sort. */
  let warmup: Families.t = {
    name: "warmup",
    text: EditorWork.definition(Elements),
    edit_after: n => EditorWork.literal(n / 2),
    by_typing: false,
    probed: false,
    largest: 4,
  };
  ignore(measure(~warmup=true, warmup, 4));
  let text = EditorWork.definition(shape, n);
  let settings = EditorWork.settings;
  let z =
    PersistentZipper.parse_text(~source="scaling", ~root=Exp, text)
    |> Option.get;
  print_endline(
    "shape size index action syntax semantics statics chunks_built items_read chunks",
  );
  List.iter(
    i => {
      /* The working chunk cache follows the last edit, even if its
         original snapshot is still available. Give each position its
         own program so no sample also has to undo the preceding edit. */
      let z = EditorWork.fresh_copy(z);
      let cached = EditorWork.statics(~settings, ~is_dynamic_term=false, z);
      let syntax = EditorWork.syntax(z, cached);
      let point = point_after(~sub=EditorWork.literal(i), text);
      let model: Editor.Model.t = {
        root: Exp,
        awaiting_offer: false,
        syntax,
        state: {
          zipper: with_caret_at(point, syntax.measured, z),
          col_target: None,
        },
      };
      let model = calculate(~settings, ~is_edited=false, cached, model);
      let prev = Measured.Incr.built^;
      let items = MakeTerm.Incr.full_analyzed^;
      skip_uncounted();
      let (m, act) =
        count(() => update(~settings, Insert("1"), cached, model));
      let (m, calc) =
        count(() => calculate(~settings, ~is_edited=true, cached, m));
      let (_, sem) =
        count(() => MakeTerm.from_zip_for_sem(m.state.zipper, ~root=Exp));
      let (_, st) =
        count(() =>
          EditorWork.statics(
            ~settings,
            ~is_dynamic_term=false,
            m.state.zipper,
          )
        );
      Printf.printf(
        "%s %d %d %d %d %d %d %d %d %d\n%!",
        name,
        n,
        i,
        act,
        calc,
        sem,
        st,
        Measured.Incr.built^ - prev,
        MakeTerm.Incr.full_analyzed^ - items,
        Array.length(m.syntax.measured.chunks),
      );
    },
    [0, n / 2, n - 1],
  );
};
/* The work of combining item maps is invisible to the node budget:
   copying one binding constructs no syntax. Replacing nearly the
   entire program must cost less than reading it once. With static
   Form.mold_of tables shrinking cold Skel.mk (read 634k -> 445k,
   patch 544k -> 431k), tree sharing stays at ~97% while removing
   each binding on its own costs >120% of a cold read. */
let large_item_budget = () => {
  let n = 128;
  let text = EditorWork.definition(Elements, n);
  let z = EditorWork.zipper_of(text);
  let old = CachedSyntax.init(~root=Exp, z);
  let point = point_after(~sub=EditorWork.literal(n / 2), text);
  let z = with_caret_at(point, old.measured, z);
  let edited = EditorWork.perform(z, [Insert("1")]);
  let cold = EditorWork.fresh_copy(edited) |> Zipper.unselect_and_zip;
  let changed = Zipper.unselect_and_zip(edited);
  skip_uncounted();
  let (_, read) = count(() => MakeTerm.program(~root=Exp, cold));
  let (_, patch) =
    count(() => MakeTerm.program(~root=Exp, ~previous=old.segment, changed));
  if (patch * 100 > 99 * read) {
    Printf.eprintf(
      "scaling: replacing one large item costs %d blocks, more than 99%% of reading it (%d)\n",
      patch,
      read,
    );
    exit(1);
  };
};

/* Editing a literal can replace the row for a whole table. Updating
   its paths must cost a fraction of reindexing all the pieces. */
let table_budget = () => {
  let n = 128;
  let text = EditorWork.definition(LocalRows, n);
  let z = EditorWork.zipper_of(text);
  let point = point_after(~sub=EditorWork.literal(n / 2), text);
  let z = with_caret_at(point, CachedSyntax.init(~root=Exp, z).measured, z);
  let cache = Outline.create();
  let rows = z => {
    let seg = MakeTerm.semantic_source(z);
    let terms = MakeTerm.program(~root=Exp, seg).terms;
    cache => Outline.build(~terms, cache, seg);
  };
  let old = EntryPath.update(EntryPath.empty, rows(z, cache));
  let edited = EditorWork.perform(z, [Insert("1")]);
  let outline = rows(edited);
  skip_uncounted();
  let (_, rebuild) = count(() => outline(Outline.create()));
  let (changed, update) = count(() => outline(cache));
  if (2 * update > rebuild) {
    Printf.eprintf(
      "scaling: updating the outline for one digit takes %d blocks, over half a full scan (%d)\n",
      update,
      rebuild,
    );
    exit(1);
  };
  let (_, cold) = count(() => EntryPath.update(EntryPath.empty, changed));
  let (_, warm) = count(() => EntryPath.update(old, changed));
  if (4 * warm > cold) {
    Printf.eprintf(
      "scaling: updating paths for one digit takes %d blocks, over a quarter of indexing the table (%d)\n",
      warm,
      cold,
    );
    exit(1);
  };
  /* A second key before statics catches up invalidates exactly the same
     checked item. It should not rebuild the set of hidden decorations. */
  let st = EditorWork.statics(~is_dynamic_term=false, z);
  let again = EditorWork.perform(edited, [Insert("2")]);
  skip_uncounted();
  /* Many misses in the same definition must still cost one index. */
  let hide = (questions, z, st) => {
    let touched = PageStatics.touched(~root=Exp, z, st);
    for (_ in 1 to questions) {
      ignore(CachedStatics.Touched.mem(Option.get(touched), Id.invalid));
    };
    touched;
  };
  let (_, sparse) = count(() => hide(1, edited, st));
  let (touched, first) = count(() => hide(n, edited, st));
  let (_, repeat) =
    count(() =>
      hide(
        n,
        again,
        {
          ...st,
          touched,
        },
      )
    );
  if (2 * sparse > first) {
    Printf.eprintf(
      "scaling: one decoration lookup takes %d blocks, over half the work of indexing the definition (%d)\n",
      sparse,
      first,
    );
    exit(1);
  };
  if (3 * first > cold) {
    Printf.eprintf(
      "scaling: hiding one definition takes %d blocks, over a third of indexing the table (%d)\n",
      first,
      cold,
    );
    exit(1);
  };
  if (4 * repeat > first) {
    Printf.eprintf(
      "scaling: invalidating the same definition twice takes %d blocks on the second key, over a quarter of the first (%d)\n",
      repeat,
      first,
    );
    exit(1);
  };
};

/* A remold often returns the same pieces in a fresh list. Giving
   that sibling run back should take one comparison pass. */
let siblings_budget = () => {
  let old =
    EditorWork.let_chain(128)
    |> EditorWork.zipper_of
    |> Zipper.unselect_and_zip;
  let copy = List.rev(List.rev(old));
  skip_uncounted();
  let (_, scan) = count(() => Segment.same_pieces(old, copy));
  let (_, restore) = count(() => Segment.restore_identity_dirty(old, copy));
  if (restore > 2 * scan) {
    Printf.eprintf(
      "scaling: restoring unchanged siblings takes %d blocks, over twice one scan (%d)\n",
      restore,
      scan,
    );
    exit(1);
  };
};

let () =
  switch (List.tl(Array.to_list(Sys.argv))) {
  | ["--typing", shape, n] =>
    /* First the token for the caret, then the clipboard text. */
    let n = int_of_string(n);
    print_endline(EditorWork.literal(n / 2));
    print_string(EditorWork.definition(definition_named(shape), n));
  | ["--definition", shape, n] => definition_counts(int_of_string(n), shape)
  | ["--list"] =>
    self_test();
    large_item_budget();
    siblings_budget();
    table_budget();
    /* The runner selects by name. A duplicate would silently skip a family. */
    let names = [
      probe,
      ...List.map((f: Families.t) => f.name, Families.all),
    ];
    if (List.length(List.sort_uniq(String.compare, names))
        != List.length(names)) {
      failwith("scaling: duplicate family name");
    };
    List.iter(print_endline, names);
  | ["--verbose", name] => check(~verbose=true, name)
  | [name] => check(~verbose=false, name)
  | []
  | [_, _, ..._] =>
    prerr_endline(
      "usage: scaling.bc.js --list | --definition SHAPE SIZE | --typing SHAPE SIZE | [--verbose] FAMILY",
    );
    exit(2);
  };
