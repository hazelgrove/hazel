open Util;
open Language;
open Haz3lcore;
open Poly;

/* What the write box offers and writes: the steps a row's goal can take,
 * what Tab takes, the strategies, and the proof terms and patches they
 * write. Everything here is a pure function of the row's goal, its scope
 * and the selection, so it can be tested without the UI. */

// Proof Terms

/* The proof terms the stepper writes. */
module Terms = {
  /* An expression sliced from a row's goal, made fit to write into the
   * proof. Its tile ids already occur in the rendered theorem, so they
   * are freshened (a duplicate id breaks `Highlight.of_tile`). It may
   * hold closures the evaluator substituted in, which have no surface
   * syntax, so their environments are inlined. */
  let embed_exp = (e: Exp.t): Exp.t =>
    e |> Substitution.in_exp(Environment.empty) |> Exp.replace_all_ids;

  let axiom_step =
      (~direction: Direction.t, ~equality: string): TermBase.Proof.term =>
    AxiomStep({
      direction,
      equality: Exp.fresh(Var(equality)),
      instantiation: None,
    });

  let algebrite_step = (~replacement: Exp.t): TermBase.Proof.term =>
    AlgebriteStep(embed_exp(replacement));

  /* `at <selector> index <index> do <step> end`, selecting the match of
   * `selector` with 0-based `index`; index 0 is written with no index. */
  let focus =
      (~selector: Exp.t, ~index: int, step: Proof.t): TermBase.Proof.term =>
    Focus({
      index: index == 0 ? None : Some(IdTagged.fresh(index)),
      selector: embed_exp(selector),
      body: step,
    });

  /* The splits start with no cases: the user adds them in the split's
   * row. */
  let cases = (~exp: Exp.t): TermBase.Proof.term =>
    Cases(embed_exp(exp), []);

  let induction = (~exp: Exp.t): TermBase.Proof.term =>
    Induction(embed_exp(exp), []);

  let forall = (): TermBase.Proof.term =>
    Forall(Pat.fresh(EmptyHole), Proof.fresh(EmptyHole));

  /* The wrapping forms start with a hole for a body, so inserting one
   * never discards proof text: the hole it replaces reappears inside the
   * new scope. Because `;` prints flat, inserting one before a step
   * reparses with that step and the rest of the chain inside the new
   * scope, which is the intended reading. */
  /* `assume <name> = <exp> => ?`. `fresh_fact_name` gives a name that
   * hides nothing in scope. */
  let assume = (~name: Var.t, ~exp: Exp.t): TermBase.Proof.term =>
    Assume(
      embed_exp(exp),
      HypPat.fresh(Var(name)),
      Proof.fresh(EmptyHole),
    );

  /* A name for a new fact that no variable or fact in `ctx` has: `h`,
   * else `h1`, `h2`, ... */
  let fresh_fact_name = (ctx: Ctx.t): Var.t => {
    let taken = x =>
      Option.is_some(Ctx.lookup_var(ctx, x))
      || Option.is_some(Ctx.lookup_theorem(ctx, x));
    let rec go = i => {
      let x = i == 0 ? "h" : "h" ++ string_of_int(i);
      taken(x) ? go(i + 1) : x;
    };
    go(0);
  };

  let revert = (~exp: Exp.t): TermBase.Proof.term =>
    Revert(embed_exp(exp), None, Proof.fresh(EmptyHole));

  let generalize = (~exp: Exp.t): TermBase.Proof.term =>
    Generalize(embed_exp(exp), Proof.fresh(EmptyHole));

  /* `have <name> = <exp> proof ? => ?`: the subproof starts as a hole
   * too. The name is in the text, where the step's bar edits it. */
  let have = (~name: Var.t, ~exp: Exp.t): TermBase.Proof.term =>
    Have(
      embed_exp(exp),
      HypPat.fresh(Var(name)),
      Proof.fresh(EmptyHole),
      Proof.fresh(EmptyHole),
    );

  /* The id of a form's argument, child 0 of its tile. `embed_exp`
   * freshens ids, so a caller can only read this back off the term. The
   * printer stamps it onto the argument's pieces, so it is also where the
   * caret lands to type into a freshly inserted form. */
  let rec arg_id = (t: TermBase.Proof.term): option(Id.t) =>
    switch (t) {
    | Parens(inner) => arg_id(inner.term)
    | Assume(e, _, _)
    | Alias(_, e, _)
    | Revert(e, _, _)
    | Generalize(e, _)
    | Have(e, _, _, _) => Some(Exp.rep_id(e))
    | Forall(p, _) => Some(Pat.rep_id(p))
    | EmptyHole
    | Invalid(_)
    | MultiHole(_)
    | Seq(_, _)
    | Related(_)
    | Cases(_, _)
    | Induction(_, _)
    | AxiomStep(_)
    | AlgebriteStep(_)
    | EvalStep
    | Focus(_) => None
    };
};

/* Edits to the proof syntax, the only way the stepper changes a proof. */
module Patches = {
  type patch = EditorTransform.patch;

  /* Where a step picked on `row` goes: in place of a hole, before a
   * step, or after the chain's last step. A hole is replaced rather than
   * extended: it stands for "the proof continues here", not for a step of
   * its own. */
  let write = (row: StepperRows.t, step: Proof.t): patch =>
    switch (row.kind) {
    | Hole =>
      EditorTransform.mk_proof_patch(~target_id=Proof.rep_id(row.step), step)
    /* `Seq(new, before)` nests left inside the enclosing chain until the
     * reparse flattens it. */
    | Step(_) =>
      EditorTransform.mk_proof_patch(
        ~target_id=Proof.rep_id(row.step),
        Proof.fresh(Seq(step, row.step)),
      )
    | End =>
      EditorTransform.mk_proof_patch(
        ~target_id=Proof.rep_id(row.step),
        Proof.fresh(Seq(row.step, step)),
      )
    };

  /* Writes `relation` before the step, in place of any written there, or
   * takes it away. */
  let relate = (step: Proof.t, relation: option(Relation.t)): patch => {
    let bare = Proof.unrelated(step);
    EditorTransform.mk_proof_patch(
      ~target_id=Proof.rep_id(step),
      switch (relation) {
      | Some(r) => Proof.fresh(Related(r, bare))
      | None => bare
      },
    );
  };

  /* Splices the step out of its chain, `;` and all, or leaves a hole
   * when it is the whole proof, so the text reads as if the step had
   * never been written. */
  let remove = (step: Proof.t): patch =>
    EditorTransform.mk_proof_remove_patch(~target_id=Proof.rep_id(step));

  /* Adds `step` to the end of a focus's steps, given its body. A body
   * that is still a hole is replaced. */
  let join = (body: Proof.t, step: Proof.t): patch =>
    EditorTransform.mk_proof_patch(
      ~target_id=Proof.rep_id(body),
      switch (StepperRows.unparen(body).term) {
      | EmptyHole => step
      | _ => Proof.fresh(Seq(body, step))
      },
    );

  /* The repair for an axiom step that doesn't apply: the same step in
   * the other direction, when that checks from the step's goal. A
   * one-step focus is drawn as its step, so it offers its step's repair. */
  let rec flip_direction =
          (~statics: ProofStatics.t, ~proof_map: ProofMap.t, step: Proof.t)
          : option(patch) =>
    switch (step.term, StepperRows.single_step(step)) {
    | (AxiomStep({direction, equality, instantiation}), _) =>
      let flipped: Proof.t = {
        ...step,
        term:
          AxiomStep({
            direction: Direction.toggle(direction),
            equality,
            instantiation,
          }),
      };
      switch (ProofMap.lookup(Proof.rep_id(step), proof_map)) {
      | Some({incoming: Some(goal), ctx, _})
          when
            Evaluator.Proofs.check_proof(~statics, ~ctx, ~goal, flipped)
            |> ProofMap.error_ids == [] =>
        Some(
          EditorTransform.mk_proof_patch(
            ~target_id=Proof.rep_id(step),
            flipped,
          ),
        )
      | _ => None
      };
    | (_, Some(inner)) => flip_direction(~statics, ~proof_map, inner)
    | (_, None) => None
    };

  /* Adding or removing a split's case rewrites the whole node. */
  let set_cases =
      (step: Proof.t, cases: list((Pat.t, Proof.t))): option(patch) => {
    let rewrite = term =>
      Some(
        EditorTransform.mk_proof_patch(
          ~target_id=Proof.rep_id(step),
          Proof.fresh(term),
        ),
      );
    switch (step.term) {
    | Cases(scrut, _) => rewrite(Cases(scrut, cases))
    | Induction(scrut, _) => rewrite(Induction(scrut, cases))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Seq(_)
    | Parens(_)
    | Related(_)
    | AxiomStep(_)
    | AlgebriteStep(_)
    | EvalStep
    | Focus(_)
    | Forall(_)
    | Assume(_)
    | Alias(_)
    | Generalize(_)
    | Revert(_)
    | Have(_) => None
    };
  };

  /* Whether the checker's `marks` on a split say cases are still to
   * write: some are missing, or it couldn't tell which are needed. This
   * decides only how a split asks for one; any split can take one. */
  let cases_missing = (marks: list(ProofMark.t)): bool =>
    List.exists(marks, ~f=m =>
      Poly.equal(m, ProofMark.InductionNotExhaustive)
      || Poly.equal(m, ProofMark.InductionScrutineeUntyped)
    );

  /* A new case, `| ? => ?`, after a split's others. Offered on every
   * split, whether or not its cases already cover its scrutinee: a case
   * the checker finds redundant says so itself. */
  let add_case = (step: Proof.t): option(patch) => {
    let new_case = (Pat.fresh(EmptyHole), Proof.fresh(EmptyHole));
    switch (step.term) {
    | Cases(_, cases)
    | Induction(_, cases) => set_cases(step, cases @ [new_case])
    | Invalid(_)
    | Related(_)
    | EmptyHole
    | MultiHole(_)
    | Seq(_)
    | Parens(_)
    | AxiomStep(_)
    | AlgebriteStep(_)
    | EvalStep
    | Focus(_)
    | Forall(_)
    | Assume(_)
    | Alias(_)
    | Generalize(_)
    | Revert(_)
    | Have(_) => None
    };
  };
};

// Goals

/* The node with `id` and the nodes enclosing it, nearest first. */
let rec self_and_ancestors = (id, e: Exp.t): option(list(Exp.t)) =>
  Id.equal(Exp.rep_id(e), id)
    ? Some([e])
    : Occurrence.children(e)
      |> List.find_map(~f=self_and_ancestors(id))
      |> Option.map(~f=path => path @ [e]);

/* The `step`s the stepper offers. The checker's `step` passes
 * through `VarLookup`s silently (Evaluator.Proofs.advance_hidden), and
 * then takes a step only at the root of its goal, so a step can't always
 * be written at its own node: in `all_lists(xs) == true` the only step is
 * the lookup of `all_lists`. Each step is offered as the step the checker
 * takes at the nearest node around it where it takes one, here
 * `all_lists(xs)`, and that node is the step's source. */
module EvalSteps = {
  /* Past this many silent steps nothing is offered, so a goal whose
   * hidden steps diverge can't hang the stepper. */
  let max_silent_steps = 64;

  let checker_step = (~env, e: Exp.t): option(EvaluatorStep.step) => {
    open OptUtil.Syntax;
    let* (_, e) =
      Evaluator.Proofs.advance_hidden(~max_steps=max_silent_steps, ~env, e);
    switch (EvaluatorStep.get_status(~settings=CoreSettings.on, e, env)) {
    | AvailableSteps(steps) => List.find(~f=EvaluatorStep.is_at_root, steps)
    | AutoStep(_) => None
    };
  };

  /* Whether the checker's `step` on `node` leaves a `case` that picks no
   * arm and has no step left to take, as `len(xs)`'s does for an unknown
   * `xs`: the step only writes out the function's cases. A `case` whose
   * scrutinee can still step may yet pick one. */
  let leaves_unpicked_case = (~env, node: Exp.t): bool =>
    switch (Evaluator.Proofs.step(~env, ~at=Root, node)) {
    | Some({ProofCheck.outgoing, _}) =>
      switch (Exp.term_of(ProofSyntax.unwrap(outgoing))) {
      | Match(_) =>
        switch (
          EvaluatorStep.get_status(~settings=CoreSettings.on, outgoing, env)
        ) {
        | AvailableSteps([]) => true
        | AvailableSteps([_, ..._])
        | AutoStep(_) => false
        }
      | _ => false
      }
    | None => false
    };

  /* The `n` for which the checker's `at <node> index <n> do` finds
   * `node` itself in `goal` rather than an equal node before it.
   *
   * None if `node` holds a negative number. Evaluation produces those,
   * but source can't spell them: written out, `-5` reads back as a
   * negation, which the checker doesn't match against the number. */
  let checker_idx = (goal: Exp.t, node: Exp.t): option(int) => {
    let rec has_negative_number = (e: Exp.t) =>
      switch (Exp.term_of(e)) {
      | Atom(Int(n)) => Bigint.compare(n, Bigint.of_int(0)) < 0
      | Atom(SInt(n)) => n < 0
      | Atom(Float(f)) => f < 0.0
      | _ => List.exists(~f=has_negative_number, Occurrence.children(e))
      };
    has_negative_number(node) ? None : Occurrence.index(node, goal);
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type kind =
    /* Evaluation's own step at the source, which the checker takes. */
    | Evaluation(EvaluatorStep.step)
    /* A redex evaluation takes no step at, such as a named function
     * applied to something that isn't a value yet, which `step`
     * contracts (`ProofCheck.Beta`). */
    | Contraction;

  /* A step on offer, by its source: the node that taking it focuses on
   * to write `step`. */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type offer = {
    source: Id.t,
    kind,
  };

  /* The steps to offer on `goal`. A step with no source the checker can
   * find isn't offered, and steps with the same source are offered once.
   * A step at the whole goal needs no selector, so it is offered even
   * where `checker_idx` refuses one. */
  let offered = (~settings: CoreSettings.t, ~env, goal: Exp.t): list(offer) => {
    let has_selector = (node: Exp.t) =>
      Id.equal(Exp.rep_id(node), Exp.rep_id(goal))
      || checker_idx(goal, node) != None;
    /* A step that evaluation takes silently first, removing parentheses
     * or an ascription, is the only step evaluation finds in the node it
     * removes, as that node is a redex itself. Where the checker takes no
     * step at that node or around it, as with `(if is_bloom(Seed) then 1
     * else 0)`, whose step is at the call inside, the steps are looked for
     * in what the node wraps. */
    let rec evaluation = (s: EvaluatorStep.step): list(offer) =>
      switch (
        self_and_ancestors(EvaluatorStep.get_step_id(s), goal)
        |> Option.value(~default=[])
        |> List.find_map(~f=node =>
             switch (checker_step(~env, node)) {
             | Some(step) when has_selector(node) =>
               Some({
                 source: Exp.rep_id(node),
                 kind: Evaluation(step),
               })
             | _ => None
             }
           )
      ) {
      | Some(offer) => [offer]
      | None =>
        switch (
          Exp.find_by_id(EvaluatorStep.get_step_id(s), goal)
          |> Option.map(~f=Exp.term_of)
        ) {
        | Some(Parens(inner) | Asc(inner, _)) =>
          EvaluatorStep.all_steps(~settings, inner, env)
          |> List.concat_map(~f=evaluation)
        | _ => []
        }
      };
    /* Every step, not the one the evaluator would take next: a hidden
     * step it would take first, such as dropping an ascription, would hide
     * the steps on every other operand. */
    let evaluations =
      EvaluatorStep.all_steps(~settings, goal, env)
      |> List.concat_map(~f=evaluation)
      |> ListUtil.dedup_f((a, b) => Id.equal(a.source, b.source));
    let contractions =
      Occurrence.in_source_order(~stop=_ => false, goal)
      |> List.filter(~f=node =>
           ProofCheck.Beta.redex(~env, node) != None
           && checker_step(~env, node) == None
           && has_selector(node)
         )
      |> List.map(~f=node =>
           {
             source: Exp.rep_id(node),
             kind: Contraction,
           }
         );
    evaluations @ contractions;
  };
};

/* The program a stepper's proof is checked in: the statics the checker
 * reads, and the variables and types in scope at the theorem. The
 * checker's scope holds only the theorems and the proof's binders, so a
 * goal's editor is typed in that scope widened with these. */
module Program = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    info_map: Statics.Map.t,
    typing: Ctx.t,
  };

  let statics = (program: t): ProofStatics.t =>
    ProofStatics.of_info_map(program.info_map);

  /* What an expression in `scope` is typed in. */
  let typing_ctx = (program: t, scope: SemanticCtx.t): Ctx.t =>
    SemanticCtx.with_typing(program.typing, scope) |> SemanticCtx.get_ctx;

  /* `proof` checked from `goal` in `scope`, rather than as part of its
   * theorem. */
  let checked =
      (
        program: t,
        ~scope: SemanticCtx.t,
        ~goal: Exp.t,
        ~expected: option(Relation.t),
        proof: Proof.t,
      )
      : ProofMap.t =>
    Evaluator.Proofs.check_proof(
      ~statics=statics(program),
      ~ctx=scope,
      ~goal,
      ~expected,
      proof,
    );

  /* `proof` checked as `checked` does, or None if the checker marks any
   * step of it. */
  let check =
      (
        program: t,
        ~scope: SemanticCtx.t,
        ~goal: Exp.t,
        ~expected: option(Relation.t),
        proof: Proof.t,
      )
      : option(ProofMap.t) => {
    let checked = checked(program, ~scope, ~goal, ~expected, proof);
    ProofMap.error_ids(checked) == [] ? Some(checked) : None;
  };

  /* The goal `proof` leaves, checked as `check` does, or None if it
   * leaves the goal as it was shown. Such a step could be taken forever:
   * `step` on `int_of_string("abc")` looks up the builtin and wraps the
   * call in an error hole, and both print as before. */
  let outgoing =
      (
        program: t,
        ~scope: SemanticCtx.t,
        ~goal: Exp.t,
        ~expected: option(Relation.t),
        proof: Proof.t,
      )
      : option(Exp.t) => {
    open OptUtil.Syntax;
    let rec shown = (e: Exp.t) =>
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (Exp.term_of(e)) {
            | DynamicErrorHole(inner, _) => shown(inner)
            | BuiltinFun(name) => Exp.fresh(Var(name))
            | _ => continue(e)
            },
        e,
      );
    let* checked = check(program, ~scope, ~goal, ~expected, proof);
    let* entry = ProofMap.lookup(Proof.rep_id(proof), checked);
    let* outgoing = entry.outgoing;
    Exp.fast_equal(shown(outgoing), shown(goal)) ? None : Some(outgoing);
  };
};

/* A step to write, and where it acts: on the row's whole goal, or through
 * a focus on one occurrence in it. */
[@deriving (show({with_path: false}), sexp, yojson)]
type pick = {
  at: option(target),
  step: Proof.t,
}
and target = {
  /* The occurrence: a node of the goal, or a run of a chain in it. */
  occurrence: Occurrence.t,
  /* What the focus writes, and which of its matches the occurrence is,
   * counting from 0. */
  selector: Exp.t,
  index: int,
};

/* The proof `pick` writes on its own: its step, focused on its target. */
let focused = (pick: pick): Proof.t =>
  switch (pick.at) {
  | None => pick.step
  | Some({selector, index, _}) =>
    Proof.fresh(Terms.focus(~selector, ~index, pick.step))
  };

/* A row's goal, prepared for stepping: its editor, which holds the
 * selection, and the steps on offer. Preparing one is expensive, so the
 * stepper keeps it with the goal it was made from (see `is_for`). The
 * goal is shown as the checker keeps it, naming the program's
 * definitions. */
module Goal = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    written: Exp.t,
    /* The scope the checker checks the goal's steps in. */
    ctx: SemanticCtx.t,
    /* The relation they are asked for (`StepperRows.asked`). */
    asked: option(Relation.t),
    /* The relation the box writes before its steps, which they are
     * checked with. */
    prefix: option(Relation.t),
    program: Program.t,
    editor: CodeSelectable.Model.t,
    /* `written` as the editor draws it: its text read back as a term,
     * with the folds the editor draws and without the ascriptions it
     * hides. */
    drawn: Exp.t,
    eval_steps: list(EvalSteps.offer),
    /* Equalities in `written` that reflexivity closes. */
    refls: list(Exp.t),
    /* What the goal was built with: how it prints, and which steps it
     * offers. */
    settings: CoreSettings.t,
  };

  let env = (goal: t) => SemanticCtx.get_env(goal.ctx);

  let statics = (goal: t): ProofStatics.t => Program.statics(goal.program);
  let laws = (goal: t): Laws.t => Laws.of_ctx(goal.ctx);

  /* What the goal is typed in. The goal is a checked term, so its numbers
   * and operators already have the format `use` gave them. */
  let typing_ctx = (goal: t): Ctx.t =>
    Program.typing_ctx(goal.program, goal.ctx);

  /* What the box's text is typed in: the goal's scope, reading numbers
   * and operators in the format `use` chose where the theorem is, as the
   * text will be read once it is written into the program. */
  let writing_ctx = (goal: t): Ctx.t =>
    Ctx.set_use_mode(typing_ctx(goal), goal.program.typing.use_mode);

  /* Where a step picked on `occurrence` acts: through a focus, unless it
   * is the whole goal. The focus writes the occurrence with as much of it
   * replaced by `$e` as still selects it, so the step survives edits to
   * the parts of the goal it doesn't need. */
  let target = (goal: t, occurrence: Occurrence.t): option(target) =>
    switch (occurrence) {
    | Node(node) when Id.equal(Exp.rep_id(node), Exp.rep_id(goal.written)) =>
      None
    | Node(_)
    | Run(_) =>
      let index =
        switch (occurrence) {
        | Node(node) => Occurrence.index(node, goal.written)
        | Run(_) =>
          Occurrence.index_of(
            ~laws=laws(goal),
            ~statics=statics(goal),
            ~env=env(goal),
            occurrence,
            goal.written,
          )
        };
      let (selector, index) =
        Occurrence.generalize(
          ~laws=laws(goal),
          ~statics=statics(goal),
          ~env=env(goal),
          ~index=Option.value(index, ~default=0),
          Occurrence.exp(occurrence),
          occurrence,
          goal.written,
        );
      Some({
        occurrence,
        selector,
        index,
      });
    };

  /* `step` picked on `node`, or None if no selector the checker reads
   * back from the proof's text finds `node` (`EvalSteps.checker_idx`). A
   * step at the root needs no selector. */
  let pick_at = (goal: t, node: Exp.t, step: Proof.t): option(pick) =>
    (
      Id.equal(Exp.rep_id(node), Exp.rep_id(goal.written))
        ? Some(0) : EvalSteps.checker_idx(goal.written, node)
    )
    |> Option.map(~f=_ =>
         {
           at: target(goal, Node(node)),
           step,
         }
       );

  /* What taking the step with source `source` writes: `step`, focused on
   * the source. */
  let step_at = (goal: t, source: Id.t): option(pick) =>
    Option.bind(Exp.find_by_id(source, goal.written), ~f=node =>
      pick_at(goal, node, Proof.fresh(EvalStep))
    );

  /* Reflexivity is the `refl` axiom at the equality `node`. */
  let refl_at = (goal: t, node: Exp.t): option(pick) =>
    pick_at(
      goal,
      node,
      Proof.fresh(
        Terms.axiom_step(~direction=Direction.Right, ~equality="refl"),
      ),
    );

  /* `step` as the box writes it: after the box's prefix, unless it is a
   * `?` left for the next step. */
  let as_written = (goal: t, step: Proof.t): Proof.t =>
    switch (goal.prefix, step.term) {
    | (Some(_), EmptyHole)
    | (None, _) => step
    | (Some(r), _) => Proof.fresh(Related(r, step))
    };

  /* Whether the step `pick` writes is one to offer. Every step and
   * reflexivity is checked here, as its goal is prepared, and one the
   * checker marks, or that changes nothing, is never offered. */
  let offers = (goal: t, pick: pick): bool =>
    Program.outgoing(
      goal.program,
      ~scope=goal.ctx,
      ~goal=goal.written,
      ~expected=goal.asked,
      as_written(goal, focused(pick)),
    )
    != None;

  let mk =
      (
        ~settings: CoreSettings.t,
        ~program: Program.t,
        ~ctx: SemanticCtx.t,
        ~asked: option(Relation.t),
        ~prefix=None,
        written: Exp.t,
      )
      : t => {
    let env = SemanticCtx.get_env(ctx);
    /* The editor draws `written` printed, and its statics are those of
     * `written` itself, as a result's are of its value. The text read
     * back is another term: its `+` is an Int's again, whatever number
     * format `use` gave the program's. That term is kept as `drawn`. */
    let drawn = ref(written);
    let editor =
      CodeSelectable.Model.mk_from_exp(~settings, ~root=Exp, written)
      |> CodeEditable.Update.calculate(
           ~settings,
           ~is_edited=true,
           ~is_dynamic_term=true,
           ~dynamics=Dynamics.Map.empty,
           ~stitch=
             read => {
               drawn := read;
               written;
             },
           ~ctx=Program.typing_ctx(program, ctx),
         );
    let bare = {
      written,
      ctx,
      asked,
      prefix,
      program,
      editor,
      drawn: drawn^,
      eval_steps: [],
      refls: [],
      settings,
    };
    let eval_steps =
      EvalSteps.offered(~settings, ~env, written)
      |> List.filter(~f=(o: EvalSteps.offer) =>
           Option.exists(step_at(bare, o.source), ~f=offers(bare))
         );
    let step_ids = List.map(~f=(o: EvalSteps.offer) => o.source, eval_steps);
    let refls =
      MatchExp.find_refls(
        ~statics=Program.statics(program),
        ~defs=env,
        written,
      )
      |> List.filter(~f=e =>
           !List.mem(step_ids, Exp.rep_id(e), ~equal=Id.equal)
           && Option.exists(refl_at(bare, e), ~f=offers(bare))
         );
    {
      ...bare,
      eval_steps,
      refls,
    };
  };

  /* Whether `goal`'s offers hold for `written` in `ctx` and `program`:
   * the same goal, with the same facts, verdicts and binders in scope; the
   * same text defining each name it or a fact uses, as a step can unfold
   * any of them, and the names those use; and the same types for its
   * parts. The checker reads those by id, and a goal kept from an earlier
   * check may have ids of its own. */
  let is_for =
      (goal: t, ~program: Program.t, ~ctx: SemanticCtx.t, written: Exp.t)
      : bool => {
    let rec text = (e: Exp.t): Exp.t =>
      switch (Exp.term_of(e)) {
      | Closure(_, inner) => text(inner)
      | FixF(p, body, Some(_)) => Exp.fresh(FixF(p, body, None))
      | _ => e
      };
    let names = (e: Exp.t): list(Var.t) => {
      let found = ref([]);
      let _: Exp.t =
        Exp.map_term(
          ~f_exp=
            (continue, e) =>
              switch (Exp.term_of(e)) {
              | Var(x) =>
                found := [x, ...found^];
                e;
              | _ => continue(e)
              },
          e,
        );
      found^;
    };
    let same_entry = (a: Ctx.entry, b: Ctx.entry) =>
      switch (a, b) {
      | (TheoremEntry(a), TheoremEntry(b)) =>
        String.equal(a.name, b.name)
        && Option.equal(Exp.fast_equal, a.prop, b.prop)
        && SemanticCtx.verdict(goal.ctx, a.id)
        == SemanticCtx.verdict(ctx, b.id)
        && List.equal(
             String.equal,
             SemanticCtx.rebound(goal.ctx, a.id),
             SemanticCtx.rebound(ctx, b.id),
           )
      | (VarEntry(a), VarEntry(b)) =>
        String.equal(a.name, b.name) && Typ.fast_equal(a.typ, b.typ)
      | _ => phys_equal(a, b)
      };
    let (statics_before, statics_after) = (
      statics(goal),
      Program.statics(program),
    );
    let rec same_types = (a: Exp.t, b: Exp.t) => {
      let same = Option.equal(Typ.fast_equal);
      let (a_kids, b_kids) = (
        Occurrence.children(a),
        Occurrence.children(b),
      );
      same(
        statics_before.typ(Exp.rep_id(a)),
        statics_after.typ(Exp.rep_id(a)),
      )
      && same(
           statics_after.typ(Exp.rep_id(a)),
           statics_after.typ(Exp.rep_id(b)),
         )
      && List.length(a_kids) == List.length(b_kids)
      && List.for_all2_exn(a_kids, b_kids, ~f=same_types);
    };
    let before = env(goal);
    let after = SemanticCtx.get_env(ctx);
    let rec same_definitions = (seen, todo) =>
      switch (todo) {
      | [] => true
      | [x, ...todo] when List.mem(seen, x, ~equal=String.equal) =>
        same_definitions(seen, todo)
      | [x, ...todo] =>
        switch (Environment.lookup(before, x), Environment.lookup(after, x)) {
        | (None, None) => same_definitions([x, ...seen], todo)
        | (Some(a), Some(b)) =>
          (phys_equal(a, b) || Exp.fast_equal(text(a), text(b)))
          && same_definitions([x, ...seen], names(text(b)) @ todo)
        | (Some(_), None)
        | (None, Some(_)) => false
        }
      };
    let fact_names =
      List.concat_map(
        ~f=((_, _, fact)) => names(fact),
        SemanticCtx.facts(ctx),
      );
    Exp.fast_equal(goal.written, written)
    && (
      phys_equal(goal.ctx, ctx)
      || List.equal(same_entry, goal.ctx.ctx.entries, ctx.ctx.entries)
      && (
        phys_equal(before, after)
        || same_definitions([], names(written) @ fact_names)
      )
    )
    && (
      phys_equal(goal.program, program)
      && phys_equal(goal.written, written)
      || same_types(goal.written, written)
    );
  };

  /* The ids of the offered steps' sources, where their underlines go. */
  let step_ids = (goal: t): list(Id.t) =>
    List.map(~f=(o: EvalSteps.offer) => o.source, goal.eval_steps);

  /* Where an underline under `node`, a node of `written`, goes in the
   * editor, which may not draw that node. Inside a folded lambda it is in
   * the editor's term but not drawn, so the underline goes on the nearest
   * drawn node around it there, the fold. A hidden ascription isn't in the
   * editor's term at all, so the underline goes on the first drawn node
   * inside it. */
  let drawn_id = (goal: t, node: Exp.t): option(Id.t) => {
    let syntax = goal.editor.editor.syntax;
    let drawn = (e: Exp.t) =>
      TermData.extreme_measures(
        Exp.rep_id(e),
        syntax.term_data,
        CachedSyntax.measured(syntax),
      )
      != None;
    let rec inside = (e: Exp.t) =>
      drawn(e)
        ? Some(e)
        : (
          switch (Occurrence.children(e)) {
          | [child] => inside(child)
          | _ => None
          }
        );
    (
      switch (self_and_ancestors(Exp.rep_id(node), goal.drawn)) {
      | Some(path) => List.find(~f=drawn, path)
      | None => inside(node)
      }
    )
    |> Option.map(~f=Exp.rep_id);
  };

  /* Where the underline marking what `row`'s step acts on goes. A goal
   * carried over from an earlier check prints the same as `row.goal` but
   * may not share its ids, so the part is found by its position in
   * `row.goal`. A focus on a run starts from the run, which is not a node
   * of `row.goal`, so the underline runs from its first operand to its
   * last: the result is the first and last node it covers. */
  let acts_on = (goal: t, row: StepperRows.t): option((Id.t, Id.t)) => {
    let place = (row_goal, part: Exp.t) =>
      Occurrence.at_same_position(
        ~from=row_goal,
        ~onto=goal.written,
        Exp.rep_id(part),
      )
      |> Option.bind(_, ~f=drawn_id(goal));
    switch (row.goal, row.acts_on) {
    | (Some(row_goal), Some(part)) =>
      let (first, last) =
        switch (
          Exp.find_by_id(Exp.rep_id(part), row_goal),
          Occurrence.Chain.head(part),
        ) {
        | (None, Some(op)) =>
          let operands =
            Occurrence.Chain.operands(op, part)
            |> List.map(~f=(o: Occurrence.Chain.operand) => o.exp);
          (
            ListUtil.hd_opt(operands) |> Option.value(~default=part),
            ListUtil.last_opt(operands) |> Option.value(~default=part),
          );
        | (Some(_), _)
        | (None, None) => (part, part)
        };
      switch (place(row_goal, first), place(row_goal, last)) {
      | (Some(first), Some(last)) => Some((first, last))
      | (None, _)
      | (_, None) => None
      };
    | (None, _)
    | (_, None) => None
    };
  };

  /* What the user selected in the goal's editor, read off the editor
   * itself so it can't lag the selection: a node, or a run of a chain
   * when the selection spans part of one. */
  let selected = (goal: t): option(Occurrence.t) => {
    let editor = goal.editor.editor;
    let part = seg =>
      SelectedPart.of_segment(
        ~measured=CachedSyntax.measured(editor.syntax),
        ~term_data=editor.syntax.term_data,
        ~term=goal.written,
        seg,
      );
    /* Spaces at the edges of a selection (a drag that starts in the space
     * before a term) belong to no term, and would widen it to the term
     * around them. */
    let trim = (seg: Segment.t) => {
      let space = (p: Piece.t) =>
        switch (p) {
        | Secondary(_) => true
        | _ => false
        };
      seg
      |> List.drop_while(~f=space)
      |> List.rev
      |> List.drop_while(~f=space)
      |> List.rev;
    };
    /* Parentheses the printer adds for precedence are in the editor but
     * not in the goal: selecting them selects what they enclose. A
     * selection made with the mouse holds them as their two shards around
     * what they enclose, rather than as one tile, so a shard of
     * parentheses at either end is dropped too. */
    let shard_of_parens = (shard, p: Piece.t) =>
      switch (p) {
      | Tile({form: Compound(Parens), shards, _}) =>
        List.equal(Int.equal, shards, [shard])
      | _ => false
      };
    let unshard = (seg: Segment.t) => {
      let seg =
        switch (seg) {
        | [first, ...rest] when shard_of_parens(0, first) => rest
        | _ => seg
        };
      switch (List.rev(seg)) {
      | [last, ...rest] when shard_of_parens(1, last) => List.rev(rest)
      | _ => seg
      };
    };
    let rec of_segment = (seg: Segment.t) => {
      let seg = trim(seg);
      switch (part(seg)) {
      | Some(part) => Some(part)
      | None =>
        switch (seg) {
        | [Tile({form: Compound(Parens), children: [inner], _})] =>
          of_segment(inner)
        | _ =>
          let inner = unshard(seg);
          List.length(inner) < List.length(seg) ? of_segment(inner) : None;
        }
      };
    };
    of_segment(editor.state.zipper.selection.content);
  };

  /* `goal` built again with `settings`. What was selected is selected
   * again, or the caret goes back to the node it was at. */
  let rebuild = (~settings: CoreSettings.t, goal: t): t => {
    let rebuilt =
      mk(
        ~settings,
        ~program=goal.program,
        ~ctx=goal.ctx,
        ~asked=goal.asked,
        ~prefix=goal.prefix,
        goal.written,
      );
    let zipper = goal.editor.editor.state.zipper;
    let syntax = rebuilt.editor.editor.syntax;
    let restore =
      switch (selected(goal)) {
      | Some(Node(node)) =>
        Some(
          Action.Select(
            Term(Id(Exp.rep_id(node), zipper.selection.focus)),
          ),
        )
      | Some(Run(_) as run) =>
        let (first, last) = Occurrence.ends(run);
        let measure = (e: Exp.t) =>
          TermData.extreme_measures(
            Exp.rep_id(e),
            syntax.term_data,
            CachedSyntax.measured(syntax),
          );
        switch (measure(first), measure(last)) {
        | (Some((start, _)), Some((_, end_))) =>
          Some(Action.Select(PointToPoint((start, end_))))
        | _ => None
        };
      | None =>
        Indicated.index(zipper)
        |> Option.map(~f=id => Action.Move(Goal(TileId(id))))
      };
    let moved =
      Option.bind(restore, ~f=action =>
        Editor.Update.update(
          ~settings,
          action,
          rebuilt.editor.statics,
          rebuilt.editor.dynamics,
          rebuilt.editor.editor,
        )
        |> Stdlib.Result.to_option
      );
    switch (moved) {
    | Some(editor) => {
        ...rebuilt,
        editor: {
          ...rebuilt.editor,
          editor,
        },
      }
    | None => rebuilt
    };
  };

  /* `goal` with nothing selected. */
  let unselected = (~settings: CoreSettings.t, goal: t): t =>
    switch (goal.editor.editor.state.zipper.selection.content) {
    | [] => goal
    | [_, ..._] =>
      switch (
        Editor.Update.update(
          ~settings,
          Unselect(None),
          goal.editor.statics,
          goal.editor.dynamics,
          goal.editor.editor,
        )
      ) {
      | Ok(editor) => {
          ...goal,
          editor: {
            ...goal.editor,
            editor,
          },
        }
      | Error(_) => goal
      }
    };
};

// Picking

/* The patch writing `pick` as a row of its own after `row`'s goal. */
let write = (row: StepperRows.t, pick: pick): Patches.patch =>
  Patches.write(row, focused(pick));

/* `steps` one after another, or None for no steps. */
let seq = (steps: list(Proof.t)): option(Proof.t) =>
  switch (List.rev(steps)) {
  | [] => None
  | [last, ...earlier] =>
    Some(
      List.fold_left(
        ~f=(rest, step) => Proof.fresh(Seq(step, rest)),
        ~init=last,
        earlier,
      ),
    )
  };

/* The patch writing `steps` after `row`'s goal, one row each, or None
 * for no steps. */
let write_steps =
    (row: StepperRows.t, steps: list(Proof.t)): option(Patches.patch) =>
  Option.map(seq(steps), ~f=Patches.write(row));

/* What taking the `idx`-th offered step writes. */
let take_step = (goal: Goal.t, idx: int): option(pick) =>
  Option.bind(List.nth(goal.eval_steps, idx), ~f=(o: EvalSteps.offer) =>
    Goal.step_at(goal, o.source)
  );

/* `proof` checked from `written` in `goal`'s scope, as `Program.check`
 * does. */
let check =
    (goal: Goal.t, written: Exp.t, proof: Proof.t): option(ProofMap.t) =>
  Program.check(
    goal.program,
    ~scope=goal.ctx,
    ~goal=written,
    ~expected=goal.asked,
    Goal.as_written(goal, proof),
  );

/* The goal a step of a checked proof leaves. */
let outgoing_of = (checked: ProofMap.t, step: Proof.t): option(Exp.t) =>
  Option.bind(ProofMap.lookup(Proof.rep_id(step), checked), ~f=e =>
    e.outgoing
  );

/* The goal `proof` leaves from `written`, as `Program.outgoing` gives
 * it. */
let outgoing = (goal: Goal.t, written: Exp.t, proof: Proof.t): option(Exp.t) =>
  Program.outgoing(
    goal.program,
    ~scope=goal.ctx,
    ~goal=written,
    ~expected=goal.asked,
    Goal.as_written(goal, proof),
  );

/* A scope's citable rules: its own facts and theorems, then the builtin
 * axioms, which `ProofCtx.of_theorem_ctx` lists last. */
let scope_and_axioms =
    (ctx: SemanticCtx.t): (list(ProofCtx.entry), list(ProofCtx.entry)) => {
  let all =
    ProofCtx.of_theorem_ctx(
      ~builtins=Axioms.v,
      ~captured=ctx.captured,
      SemanticCtx.get_ctx(ctx),
    );
  ListUtil.split_n(List.length(all) - List.length(Axioms.v), all);
};

// The write box

/* What Tab takes in an empty write box: reflexivity when it closes the
 * goal, or else the goal's next eval step. With part of the goal selected,
 * the step is the selection's own, and the ghost is what the selection
 * becomes. */
module Ghost = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    /* The rule's name, shown beside the Tab key. */
    rule: string,
    pick,
    /* As the row would show it. */
    result: Exp.t,
  };

  let on_node = (goal: Goal.t, ~selected: option(Exp.t)): option(t) => {
    open OptUtil.Syntax;
    /* A step on `(1 + 1)` has the parens as its source, so a selection of
     * `1 + 1` takes in the parens around it. */
    let rec widen = (node, ancestors) =>
      switch (ancestors) {
      | [parens, ...rest] =>
        switch (Exp.term_of(parens)) {
        | Parens(_) => widen(parens, rest)
        | _ => node
        }
      | [] => node
      };
    let node =
      switch (selected) {
      | Some(s) =>
        switch (self_and_ancestors(Exp.rep_id(s), goal.written)) {
        | Some([_, ...ancestors]) => widen(s, ancestors)
        | Some([])
        | None => s
        }
      | None => goal.written
      };
    let is_node = (e: Exp.t) => Id.equal(Exp.rep_id(e), Exp.rep_id(node));
    let inside = id => Exp.find_by_id(id, node) != None;
    /* The step to take in `node`. On an equation, a part that also occurs
     * on the other side is left alone, as stepping it only makes the sides
     * differ, and the left side goes first; then the outermost part. With
     * nothing selected, evaluation's own steps come first, so a redex it
     * won't contract yet doesn't displace the step it takes; a contraction
     * is taken only where evaluation has no step to take, as in
     * `size(Seed :: harvest(us))`, whose argument is stuck on `us`.
     *
     * A step that leaves a `case` with no arm picked is passed over, as
     * it only writes out the function's cases, unless its part is the
     * very thing selected. */
    let preferred_step = {
      let asked_for = (source: Exp.t) => selected != None && is_node(source);
      let passed_over = (source: Exp.t) =>
        !asked_for(source)
        && EvalSteps.leaves_unpicked_case(~env=Goal.env(goal), source);
      let sides =
        switch (Exp.term_of(ProofSyntax.unwrap(node))) {
        | BinOp(Poly(Equals), l, r) => Some((l, r))
        | _ => None
        };
      let rank = (source: Exp.t) => {
        let (shared, right) =
          switch (sides) {
          | Some((l, r)) =>
            let on_left = Exp.find_by_id(Exp.rep_id(source), l) != None;
            (Occurrence.index(source, on_left ? r : l) != None, !on_left);
          | None => (false, false)
          };
        let depth =
          self_and_ancestors(Exp.rep_id(source), node)
          |> Option.value_map(~default=0, ~f=List.length);
        (shared, right, depth);
      };
      let best = (~contractions: bool) =>
        goal.eval_steps
        |> List.mapi(~f=(idx, offer) => (idx, offer))
        |> List.filter(~f=((_, offer: EvalSteps.offer)) =>
             inside(offer.source)
             && (
               switch (offer.kind) {
               | Contraction => contractions
               | Evaluation(_) => true
               }
             )
           )
        |> List.filter_map(~f=((idx, offer: EvalSteps.offer)) =>
             Exp.find_by_id(offer.source, goal.written)
             |> Option.map(~f=source => (rank(source), idx, source))
           )
        |> List.stable_sort(~compare=((a, _, _), (b, _, _)) =>
             compare(a, b)
           )
        |> List.find(~f=((_, _, source)) => !passed_over(source))
        |> Option.map(~f=((_, idx, _)) => idx);
      switch (selected) {
      | Some(_) => best(~contractions=true)
      | None =>
        switch (best(~contractions=false)) {
        | Some(idx) => Some(idx)
        | None => best(~contractions=true)
        }
      };
    };
    /* Reflexivity inside the part, as in `n == 1 ==> n == n`, only when
     * no eval step is left. */
    let candidate =
      switch (List.exists(~f=is_node, goal.refls), preferred_step) {
      | (true, _) =>
        Goal.refl_at(goal, node) |> Option.map(~f=pick => ("refl", pick))
      | (false, Some(idx)) =>
        take_step(goal, idx) |> Option.map(~f=pick => ("step", pick))
      | (false, None) =>
        List.find(~f=(e: Exp.t) => inside(Exp.rep_id(e)), goal.refls)
        |> Option.bind(~f=Goal.refl_at(goal))
        |> Option.map(~f=pick => ("refl", pick))
      };
    let* (rule, pick) = candidate;
    let proof = focused(pick);
    let* checked = check(goal, goal.written, proof);
    /* What `node` becomes. A focus keeps the ids around the occurrence it
     * replaces, so a selection wider than the step's own part is found by
     * its id. */
    let+ result =
      switch (pick.at) {
      | Some({occurrence: part, _})
          when
            !Id.equal(Exp.rep_id(Occurrence.node(part)), Exp.rep_id(node)) =>
        outgoing_of(checked, proof)
        |> Option.bind(_, ~f=Exp.find_by_id(Exp.rep_id(node)))
      | Some(_)
      | None => outgoing_of(checked, pick.step)
      };
    {
      rule,
      pick,
      result,
    };
  };

  /* On a run: the outermost step in the first operand that has one, as
   * on a selected node, or else the step of the run itself, as `2 + 3` of
   * `1 + 2 + 3` steps. */
  let on_run = (goal: Goal.t, run: Occurrence.run): option(t) => {
    open OptUtil.Syntax;
    let outermost_in = (o: Occurrence.Chain.operand) => {
      let depth = id =>
        self_and_ancestors(id, o.exp) |> Option.map(~f=List.length);
      Goal.step_ids(goal)
      |> List.mapi(~f=(idx, id) => Option.map(depth(id), ~f=d => (d, idx)))
      |> List.filter_map(~f=Fn.id)
      |> List.stable_sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
      |> List.map(~f=snd)
      |> ListUtil.hd_opt;
    };
    let* pick =
      switch (List.find_map(run.operands, ~f=outermost_in)) {
      | Some(idx) => take_step(goal, idx)
      | None =>
        Goal.target(goal, Run(run))
        |> Option.map(~f=at =>
             {
               at: Some(at),
               step: Proof.fresh(EvalStep),
             }
           )
      };
    let proof = focused(pick);
    let* checked = check(goal, goal.written, proof);
    /* What the run becomes. A step inside an operand leaves the chain's
     * id and the operands around the run. The stepped operand can become
     * several, as `inc(2 + 3)` contracts to `2 + 3 + 1`, which joins the
     * chain. */
    let+ result =
      switch (pick.at) {
      | Some({occurrence: Run(_), _}) => outgoing_of(checked, pick.step)
      | Some({occurrence: Node(_), _})
      | None =>
        let* outgoing = outgoing_of(checked, proof);
        let* chain = Exp.find_by_id(Exp.rep_id(run.chain), outgoing);
        let* (_, rest) =
          ListUtil.split_n_opt(
            List.length(run.before),
            Occurrence.Chain.operands(run.law.head, chain),
          );
        let* (operands, _) =
          ListUtil.split_n_opt(
            List.length(rest) - List.length(run.after),
            rest,
          );
        switch (operands) {
        | [first, ...others] =>
          Some(Occurrence.Chain.join_all(run.law.head, first.exp, others))
        | [] => None
        };
      };
    {
      rule: "step",
      pick,
      result,
    };
  };

  let mk = (goal: Goal.t, ~selected: option(Occurrence.t)): option(t) =>
    switch (selected) {
    | Some(Run(run)) => on_run(goal, run)
    | Some(Node(node)) => on_node(goal, ~selected=Some(node))
    | None => on_node(goal, ~selected=None)
    };
};

/* The Proof strategy tab: the goal's own introduction, then the
 * strategies any goal can use. Each writes its form with holes for the
 * user to fill in. */
module Strategies = {
  type strategy = {
    label: string,
    /* What it writes and what for. */
    tooltip: string,
    writes: TermBase.Proof.term,
  };

  /* Those the checker accepts from the goal. `assume` is offered only on
   * an implication `A ==> B`, and writes `A` in for its fact. */
  let intros = (goal: Goal.t): list(strategy) => {
    let written = goal.written;
    let assume =
      switch (ProofSyntax.implication(written)) {
      | None => []
      | Some((antecedent, _)) => [
          {
            label: "Assume",
            tooltip: "Writes `assume h = A =>`: for a goal A ==> B, adds A as the fact h and proves B",
            writes:
              Terms.assume(
                ~name=Terms.fresh_fact_name(Goal.typing_ctx(goal)),
                ~exp=antecedent,
              ),
          },
        ]
      };
    [
      {
        label: "Forall",
        tooltip: "Writes `forall x =>`: names the argument, to prove the body for any x",
        writes: Terms.forall(),
      },
      ...assume,
    ]
    |> List.filter(~f=s =>
         check(goal, written, Proof.fresh(s.writes)) != None
       );
  };

  /* `goal` names the fact `have` adds, as for `assume`. */
  let general = (goal: Goal.t): list(strategy) => {
    let hole = Exp.fresh(EmptyHole);
    [
      {
        label: "Induction",
        tooltip: "Writes `induction x end`: one case per form of x, each with its inductive hypotheses",
        writes: Terms.induction(~exp=hole),
      },
      {
        label: "Cases",
        tooltip: "Writes `cases e end` on any expression: one case per form of its value, each with its case equation `case_eq`",
        writes: Terms.cases(~exp=hole),
      },
      {
        label: "Have",
        tooltip: "Writes `have h = ? proof ? =>`: proves a stepping-stone fact h first, then uses it here",
        writes:
          Terms.have(
            ~name=Terms.fresh_fact_name(Goal.typing_ctx(goal)),
            ~exp=hole,
          ),
      },
      {
        label: "Generalize",
        tooltip: "Writes `generalize x =>`: makes x arbitrary again, a forall in the goal, e.g. before induction",
        writes: Terms.generalize(~exp=hole),
      },
      {
        label: "Revert",
        tooltip: "Writes `revert <fact> =>`: moves a fact back into the goal as fact ==> goal, e.g. before induction",
        writes: Terms.revert(~exp=hole),
      },
    ];
  };
};
