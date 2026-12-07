---
schemaVersion: 1
prNumber: 2999
prOwner: hazelgrove
prRepo: hazel
baseSha: 6d7ab68ec360ed7dab84294ce7a43d50a7b550cf
headSha: 7abc6c0dec81a3bd7d1a8dfab840d868d5fda1e1
---

# The stepper is a view of the proof, with a write box

A theorem's proof now draws as a stepper: a chain of goals joined by step lozenges, read off the proof syntax and the checker's proof map, and changed only by patches to the program text. An unfinished proof ends in a write box, which searches for steps that reach a typed goal. The cell stepper comes back as a hidden theorem whose goal is the cell's program.

## Rows are a view of the proof and its check

`StepperRows` walks the proof and the `ProofMap` and gives one row per step, holding the goal that step starts from. A chain that ends in a step gets one more row for that step's outgoing goal. Nested bodies and focuses become nested chains. Rows are not stored: they are walked again on every render. The only state `StepperView` keeps is each row's goal editor, which holds the selection, and its write box.

<details open>
<summary><code>src/web/app/editors/stepper/StepperRows.re</code> · StepperRows.re: a proof and its proof map as rows.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperRows.re" summary="StepperRows.re: a proof and its proof map as rows." baseBlob="7c9db5af2b18cb02cf1a81a2424a962aafaed60a" -->

```diff
@@ -0,0 +1,395 @@
+open Util;
+open Language;
+open Poly;
+
+/* The stepper's rows, read off the proof syntax and the checker's
+ * ProofMap. Nothing here is stored: the view and the state pass walk the
+ * proof again each time.
+ *
+ * Each step of a `;` chain is a row, showing the goal the step starts
+ * from. A chain that ends in a step gets one more row, the step's
+ * outgoing goal, where the proof continues. A form's body and a focus's
+ * steps are chains of their own, nested in the form's row. A focus of one step is
+ * drawn as that step, so it nests nothing. */
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type side =
+  | Incoming
+  | Outgoing;
+
+/* A step's own row is keyed by the step's id on the incoming side. The
+ * row after a chain's last step is keyed by that step's id on the
+ * outgoing side. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type key = (Id.t, side);
+
+type t = {
+  key,
+  /* The step the row shows, or for an `End` row the step it follows. */
+  step: Proof.t,
+  kind,
+  /* The checker's entry for `step`; None until the proof is checked. */
+  entry: option(ProofMap.entry),
+  /* The goal the row shows, as the checker wrote it. None when there is
+   * none to show: nothing checked yet, or an earlier step broke. */
+  goal: option(Exp.t),
+  /* The id in `goal` of the part the step acts on: the occurrence a focus
+   * selected, or all of `goal` for a step that rewrites it whole. None
+   * for a step that changes the goal's shape or closes it from facts
+   * (forall). */
+  acts_on: option(Id.t),
+  /* Whether a step can be written at the row, in its write box: in place
+   * of a hole, or after the chain's last step where the proof goes on. */
+  continues: bool,
+}
+and kind =
+  /* A written `?` or unparseable text. A step picked here replaces it. */
+  | Hole
+  /* A step. A step picked here goes in before it. */
+  | Step(nested)
+  /* Past the chain's last step. A step picked here extends the chain. */
+  | End
+and nested =
+  | Leaf
+  /* The body of a forall. */
+  | Body(list(t))
+  /* The steps of a focus of more than one step. */
+  | Focus(list(t));
+
+/* Grouping parens are transparent: `( forall x => ? )` is a forall row. */
+let rec unparen = (p: Proof.t): Proof.t =>
+  switch (p.term) {
+  | Parens(inner) => unparen(inner)
+  | _ => p
+  };
+
+/* The step a proof starts with, and the rest of its `;` chain. */
+let rec split = (p: Proof.t): (Proof.t, option(Proof.t)) => {
+  let p = unparen(p);
+  switch (p.term) {
+  | Seq(head, tail) =>
+    switch (unparen(head)) {
+    /* Inserting a step before another writes `Seq(Seq(new, old), tail)`
+     * until a reparse flattens it, so re-associate it to keep the head a
+     * single step. The rebuilt node reuses the inner Seq's ids, which no
+     * row reads. */
+    | {term: Seq(a, b), _} as inner =>
+      split({
+        ...p,
+        term:
+          Seq(
+            a,
+            {
+              ...inner,
+              term: Seq(b, tail),
+            },
+          ),
+      })
+    | head => (head, Some(tail))
+    }
+  | _ => (p, None)
+  };
+};
+
+/* The one step of a focus drawn as that step's line: a step with no
+ * nested rows of its own. */
+let single_step = (focus: Proof.t): option(Proof.t) =>
+  switch (focus.term) {
+  | Focus({body, _}) =>
+    let inner = unparen(body);
+    switch (inner.term) {
+    | AxiomStep(_)
+    | EvalStep => Some(inner)
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_)
+    | Seq(_)
+    | Parens(_)
+    | Focus(_)
+    | Forall(_) => None
+    };
+  | _ => None
+  };
+
+/* A form proving a goal of its own (forall) passes
+ * its goal through until its body closes it, so the proof doesn't go on
+ * after it. */
+let passes_goal_through = (step: Proof.t): bool =>
+  switch (unparen(step).term) {
+  | Forall(_) => true
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_)
+  | Seq(_)
+  | Parens(_)
+  | AxiomStep(_)
+  | EvalStep
+  | Focus(_) => false
+  };
+
+/* The rows of the chain `proof`. With `open_end` off, a step can't be
+ * written after the chain's last one: the chain is a focus's steps, and
+ * more steps follow the focus, so a step there would go between rows. */
+let rec chain =
+        (~proof_map: ProofMap.t, ~open_end=true, proof: Proof.t): list(t) => {
+  let (step, tail) = split(proof);
+  let lookup = p => ProofMap.lookup(Proof.rep_id(p), proof_map);
+  /* A one-step focus's row is its step's: the step's marks and side
+   * conditions, unless the focus itself is at fault. */
+  let entry =
+    switch (lookup(step), Option.bind(single_step(step), ~f=lookup)) {
+    | (Some(focus), Some(inner)) =>
+      Some({
+        ...focus,
+        marks: focus.marks == [] ? inner.marks : focus.marks,
+        obligations: focus.obligations @ inner.obligations,
+      })
+    | (entry, _) => entry
+    };
+  let goal =
+    switch (entry) {
+    /* After any automatic steps the checker took first. */
+    | Some({incoming: Some(incoming), auto_incoming, _}) =>
+      Some(
+        List.fold_left(~f=(_, (_, e)) => e, ~init=incoming, auto_incoming),
+      )
+    | Some({incoming: None, _})
+    | None => None
+    };
+  let nested = chain(~proof_map, ~open_end=true);
+  let acts_on =
+    switch (step.term) {
+    /* The checker starts a focus's body from the occurrence it selected. */
+    | Focus({body, _}) =>
+      lookup(body)
+      |> Option.bind(_, ~f=(e: ProofMap.entry) => e.incoming)
+      |> Option.map(~f=Exp.rep_id)
+    | AxiomStep(_)
+    | EvalStep => Option.map(~f=Exp.rep_id, goal)
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_)
+    | Seq(_)
+    | Parens(_)
+    | Forall(_) => None
+    };
+  let row = kind => {
+    key: (Proof.rep_id(step), Incoming),
+    step,
+    kind,
+    entry,
+    goal,
+    acts_on,
+    continues: kind == Hole,
+  };
+  let row =
+    switch (step.term) {
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_) => row(Hole)
+    | AxiomStep(_)
+    | EvalStep => row(Step(Leaf))
+    | Focus({body, _}) =>
+      row(
+        Step(
+          single_step(step) == None
+            ? Focus(
+                chain(~proof_map, ~open_end=open_end && tail == None, body),
+              )
+            : Leaf,
+        ),
+      )
+    | Forall(_, body) => row(Step(Body(nested(body))))
+    /* `split` leaves neither at the head. */
+    | Parens(_)
+    | Seq(_, _) => row(Step(Leaf))
+    };
+  switch (tail, row.kind) {
+  | (Some(tail), _) => [row, ...chain(~proof_map, ~open_end, tail)]
+  /* A hole at the end already stands for "the proof continues here". */
+  | (None, Hole) => [row]
+  | (None, Step(_) | End) => [
+      row,
+      {
+        key: (Proof.rep_id(step), Outgoing),
+        step,
+        kind: End,
+        entry,
+        goal: Option.bind(entry, ~f=(e: ProofMap.entry) => e.outgoing),
+        acts_on: None,
+        continues: open_end && !passes_goal_through(step),
+      },
+    ]
+  };
+};
+
+/* The rows of a theorem's proof. A proof that reads Refuted can't go on,
+ * as one at `true` can't, so none of its rows continues. */
+let of_theorem = (~proof_map: ProofMap.t, proof: Proof.t): list(t) => {
+  let rec closed = (rows: list(t)): list(t) =>
+    List.map(
+      ~f=
+        row =>
+          {
+            ...row,
+            continues: false,
+            kind:
+              switch (row.kind) {
+              | Step(Body(rows)) => Step(Body(closed(rows)))
+              | Step(Focus(rows)) => Step(Focus(closed(rows)))
+              | Step(Leaf)
+              | Hole
+              | End => row.kind
+              },
+          },
+      rows,
+    );
+  let rows = chain(~proof_map, proof);
+  ProofMap.full_status_of_proof(proof_map, proof) == Refuted
+    ? closed(rows) : rows;
+};
+
+/* Whether the row shows a goal still to prove: the goal a form passes on
+ * after its body, until the body proves it. The last row of a focus's
+ * chain is the focused part rewritten, which is no goal. */
+let is_unproven = (~proof_map: ProofMap.t, row: t): bool =>
+  row.kind == End
+  && passes_goal_through(row.step)
+  && ProofMap.status_of_proof(proof_map, row.step) != Some(true);
+
+/* Every row, nested chains included. */
+let rec all = (rows: list(t)): list(t) =>
+  List.concat_map(
+    ~f=
+      row =>
+        [
+          row,
+          ...switch (row.kind) {
+             | Step(Body(rows)) => all(rows)
+             | Step(Focus(rows)) => all(rows)
+             | Step(Leaf)
+             | Hole
+             | End => []
+             },
+        ],
+    rows,
+  );
+
+/* The goal a chain's rows reach: its last step's outgoing goal. A
+ * trailing hole passes its incoming goal through. */
+let reached = (rows: list(t)): option(Exp.t) =>
+  switch (ListUtil.last_opt(rows)) {
+  | Some({kind: End, goal, _}) => goal
+  | Some({kind: Hole | Step(_), entry, _}) =>
+    Option.bind(entry, ~f=(e: ProofMap.entry) => e.outgoing)
+  | None => None
+  };
+
+/* The scope a step written at the row is checked in. */
+let ctx = (row: t): option(SemanticCtx.t) =>
+  Option.map(~f=(e: ProofMap.entry) => e.ctx, row.entry);
+
+/* The side conditions a step row shows: the obligations its step
+ * incurs. */
+let side_conditions = (row: t): list(Obligation.t) =>
+  switch (row.kind, row.entry) {
+  | (Hole | End, _)
+  | (Step(_), None) => []
+  | (Step(Leaf | Body(_) | Focus(_)), Some(entry)) => entry.obligations
+  };
+
+/* Whether the step's arms take its goal over, so that nothing follows it
+ * in the chain: a form's body. (A focus hands back the rewritten one.) */
+let hands_off_goal = (row: t): bool =>
+  switch (row.kind) {
+  | Step(Body(_)) => true
+  | Step(Leaf | Focus(_))
+  | Hole
+  | End => false
+  };
+
+/* How a step is drawn between its row and the next. */
+type layout =
+  /* A line, with the step's lozenge on it. */
+  | Line
+  /* The line opened into a block: the side conditions shown open, by
+   * index into `side_conditions`, then, with `arms`, the goals the step
+   * creates. */
+  | Block({
+      conditions: list(int),
+      arms: bool,
+    });
+
+/* `expanded` is the indices of the side conditions the user opened. */
+let layout = (row: t, ~expanded: list(int)): layout => {
+  let count = List.length(side_conditions(row));
+  let conditions =
+    List.dedup_and_sort(~compare=Int.compare, expanded)
+    |> List.filter(~f=i => i >= 0 && i < count);
+  let arms =
+    switch (row.kind) {
+    | Step(Body(_) | Focus(_)) => true
+    | Step(Leaf)
+    | Hole
+    | End => false
+    };
+  conditions == [] && !arms
+    ? Line
+    : Block({
+        conditions,
+        arms,
+      });
+};
+
+type row = t;
+
+/* A row's status, from the marks the checker recorded for its step. */
+module Status = {
+  type t =
+    /* Checked, with no marks. Says nothing about whether the goal is
+     * proven. */
+    | Clean
+    /* Clean, but the step's own arguments hold a hole: a forall
+     * binder, an axiom target.
+     * Holes in nested proofs don't count: each has a row of its own. */
+    | Incomplete
+    /* At fault: the highest-priority mark. */
+    | Broken(ProofMark.t)
+    /* An earlier row is at fault, so this one has no incoming goal. */
+    | Blocked
+    /* Not checked yet. */
+    | Pending;
+
+  let of_row = (row: row): t =>
+    switch (row.kind, row.entry) {
+    /* An `End` row has no step of its own to be at fault. */
+    | (End, _) => Clean
+    | (Hole | Step(_), None) => Pending
+    | (Hole | Step(_), Some({marks, _})) =>
+      let blocked =
+        List.mem(marks, ProofMark.MissingIncoming, ~equal=Poly.equal);
+      switch (blocked, ProofMark.highest(marks), row.kind) {
+      | (true, _, _) => Blocked
+      | (false, Some(m), _) => Broken(m)
+      | (false, None, Step(_))
+          when
+            Proof.args_have_hole(row.step)
+            || Option.value_map(
+                 single_step(row.step),
+                 ~default=false,
+                 ~f=Proof.args_have_hole,
+               ) =>
+        Incomplete
+      | (false, None, _) => Clean
+      };
+    };
+
+  let broken_mark = (status: t): option(ProofMark.t) =>
+    switch (status) {
+    | Broken(mark) => Some(mark)
+    | Clean
+    | Incomplete
+    | Blocked
+    | Pending => None
+    };
+};
```

</details>

<details open>
<summary><code>src/web/view/StepperView.re</code> · StepperView.re: rows, lozenges and popups, and the write box.</summary>

<!-- changetour:hunk file="src/web/view/StepperView.re" highlights="new:1-16" summary="StepperView.re: rows, lozenges and popups, and the write box." baseBlob="79a7cb213d00d212c6bc1d6b5929d451e2bf1208" -->

```diff
@@ -0,0 +1,2521 @@
+open Util;
+open Language;
+open Poly;
+
+/* The stepper: a proof drawn as a chain of rows, one per step, each
+ * showing the goal the step starts from and the step's justification.
+ * Where a chain is unfinished, its last row holds the write box, where the
+ * user writes the next step.
+ *
+ * The rows are a projection of the proof syntax and the checker's
+ * ProofMap (StepperRows), walked again on every render. A row changes
+ * the proof only by patching its syntax (StepperPicker.Patches); the
+ * next check gives the next rows. The only state is each row's own UI
+ * state: its goal's editor, which holds the selection, and its write
+ * box. */
+
+/* This file follows conventions in [docs/ui-architecture.md] */
+
+module Rows = StepperRows;
+module Picker = StepperPicker;
+
+module Model = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type tab =
+    | Write
+    | Step;
+
+  /* The write box at the end of an unfinished chain. Its text stays while
+   * the row exists, and goes with it. */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type box = {
+    /* None until the user picks a tab: then the stepper's default. */
+    tab: option(tab),
+    editor: CodeEditable.Model.t,
+    /* What Tab takes, for the goal and its selection. */
+    ghost: option(Picker.Ghost.t),
+    /* The search for steps to the typed goal, while the box holds a
+     * complete expression. */
+    search: option(StepSearch.t),
+    /* The rules' uses listed under the box, while it holds text. */
+    suggestions: option(StepSearch.Suggestions.t),
+    /* The listed item chosen with the arrow keys. */
+    chosen: option(int),
+    /* Counts the searches started and the slices run, so that each
+     * render of a running search asks for its next slice once. */
+    generation: int,
+    /* Counts the changes to what the box searches for. */
+    edits: int,
+    /* Whether typing has paused since the last edit. Until it has, a
+     * search that found nothing doesn't say so: the text is likely half
+     * typed. */
+    paused: bool,
+  };
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type local = {
+    goal: Picker.Goal.t,
+    /* For a row where its chain continues. */
+    box: option(box),
+    /* The side conditions shown open, by index into the row's
+     * `StepperRows.side_conditions`. */
+    expanded: list(int),
+    /* The program is being checked again, so the row offers nothing: its
+     * goal is from the last check, or, for a step written since, it is the
+     * goal of the row above, shown until the check gives the row its own. */
+    checking: bool,
+    /* Where the goal editor's highlights and lines go. */
+    deco: StepperEditor.Deco.t,
+  };
+
+  /* A write from a row's box, kept until the steps written are checked. */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type write = {
+    /* The goal of the row written from, which the rows of the steps
+     * written show until they are checked. */
+    from: Picker.Goal.t,
+    /* The box where the proof goes on, and the tab it opens on: the tab
+     * written from. That box exists only once the write is reparsed. */
+    next: Rows.key,
+    tab: option(tab),
+  };
+
+  /* Each row's state, by its key (StepperRows.key). */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    incoming: Id.Map.t(local),
+    outgoing: Id.Map.t(local),
+    last_write: option(write),
+  };
+
+  let init = {
+    incoming: Id.Map.empty,
+    outgoing: Id.Map.empty,
+    last_write: None,
+  };
+
+  let find = ((id, side): Rows.key, model: t): option(local) =>
+    switch (side) {
+    | Incoming => Id.Map.find_opt(id, model.incoming)
+    | Outgoing => Id.Map.find_opt(id, model.outgoing)
+    };
+
+  let add = ((id, side): Rows.key, local: local, model: t): t =>
+    switch (side) {
+    | Incoming => {
+        ...model,
+        incoming: Id.Map.add(id, local, model.incoming),
+      }
+    | Outgoing => {
+        ...model,
+        outgoing: Id.Map.add(id, local, model.outgoing),
+      }
+    };
+
+  /* Whether the box's search or suggestions have work left. */
+  let running = (box: box): bool =>
+    switch (box.search, box.suggestions) {
+    | (Some({status: Searching, _}), _) => true
+    | (_, Some(suggestions)) => !StepSearch.Suggestions.is_done(suggestions)
+    | (_, None) => false
+    };
+
+  /* The box's tabs, its default first. A cell's stepper steps a program,
+   * so it starts on Step. */
+  let tabs = (~settings as _: CoreSettings.t, ~cell: bool): list(tab) =>
+    cell ? [Step, Write] : [Write, Step];
+
+  /* Whether nothing is typed in the box. */
+  let is_empty = (box: box): bool =>
+    switch (Exp.term_of(CodeEditable.Model.get_statics(box.editor).term)) {
+    | EmptyHole => true
+    | _ => false
+    };
+};
+
+/* The goal editors drawn last, by row key. A row whose goal editor's
+ * inputs are all the same objects as when it was drawn gets the same node,
+ * which the virtual DOM then skips. Kept outside the model, as only the
+ * view uses it.
+ *
+ * A kept node keeps the handlers it was drawn with, so they call those of
+ * the latest render instead, which each render sets: a click acts on the
+ * proof as it is, not as it was when the node was drawn. */
+module Drawn = {
+  type inputs = {
+    editor: StepperEditor.Model.t,
+    focused: bool,
+    settings: Settings.t,
+    font_metrics: FontMetrics.t,
+    meta_down: bool,
+    color_highlights: option(ColorSteps.colorMap),
+  };
+
+  type handlers = {
+    signal: StepperEditor.View.event => Ui_effect.t(unit),
+    inject: StepperEditor.Update.t => Ui_effect.t(unit),
+    keys: Key.t => option(Ui_effect.t(unit)),
+  };
+
+  type entry = {
+    inputs,
+    node: Virtual_dom.Vdom.Node.t,
+    current: ref(handlers),
+  };
+
+  let entries: Hashtbl.t(Rows.key, entry) = Hashtbl.create(64);
+
+  /* Goal editors drawn again, and reused. */
+  let drawn = ref(0);
+  let reused = ref(0);
+
+  let same = (a: inputs, b: inputs) =>
+    phys_equal(a.editor.editor, b.editor.editor)
+    && phys_equal(a.editor.deco, b.editor.deco)
+    && a.editor.hints == b.editor.hints
+    && a.editor.replacing == b.editor.replacing
+    && a.editor.previewing == b.editor.previewing
+    && a.focused == b.focused
+    && phys_equal(a.settings, b.settings)
+    && phys_equal(a.font_metrics, b.font_metrics)
+    && a.meta_down == b.meta_down
+    && phys_equal(a.color_highlights, b.color_highlights);
+
+  let view =
+      (
+        key: Rows.key,
+        inputs: inputs,
+        handlers: handlers,
+        draw: handlers => Virtual_dom.Vdom.Node.t,
+      )
+      : Virtual_dom.Vdom.Node.t =>
+    switch (Hashtbl.find_opt(entries, key)) {
+    | Some(entry) when same(entry.inputs, inputs) =>
+      entry.current := handlers;
+      incr(reused);
+      entry.node;
+    | Some(_)
+    | None =>
+      let current = ref(handlers);
+      let node =
+        draw({
+          signal: e => current^.signal(e),
+          inject: a => current^.inject(a),
+          keys: k => current^.keys(k),
+        });
+      Hashtbl.replace(
+        entries,
+        key,
+        {
+          inputs,
+          node,
+          current,
+        },
+      );
+      incr(drawn);
+      node;
+    };
+
+  /* Forgets the rows of `before` that `after` doesn't have. */
+  let prune = (~before: Model.t, ~after: Model.t) => {
+    let forget = (side: Rows.side, kept, id, _) =>
+      if (!Id.Map.mem(id, kept)) {
+        Hashtbl.remove(entries, (id, side));
+      };
+    Id.Map.iter(forget(Incoming, after.incoming), before.incoming);
+    Id.Map.iter(forget(Outgoing, after.outgoing), before.outgoing);
+  };
+};
+
+/* A row's actions. The stepper's other kind of action, a patch to the
+ * proof, goes to whoever owns the proof text (`~edit_syntax`). */
+module Update = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type action =
+    | Goal(CodeSelectable.Update.t)
+    | Tab(Model.tab)
+    | BoxEditor(CodeEditable.Update.t)
+    /* Runs a slice of the box's search, if it is still the search of
+     * that generation. */
+    | SearchSlice(int)
+    /* Typing has paused since the edit counted, unless another came
+     * after it. */
+    | Paused(int)
+    /* An item listed under the box, by index, or none. */
+    | Choose(option(int))
+    /* Replaces the box's text with a name it completes to. */
+    | Complete(string)
+    | ToggleCondition(int)
+    /* A step was written at the row, and the proof goes on at the box
+     * with this key, which keeps the row's tab. */
+    | Wrote(Rows.key);
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = (Rows.key, action);
+
+  /* The box's text is an expression in the goal's scope. */
+  let box_settings = (_goal: Picker.Goal.t, settings: CoreSettings.t) => settings;
+
+  let calculate_box = (~settings, goal: Picker.Goal.t, editor) =>
+    CodeEditable.Update.calculate(
+      ~settings=box_settings(goal, settings),
+      ~is_edited=true,
+      ~is_dynamic_term=true,
+      ~dynamics=Dynamics.Map.empty,
+      ~stitch=x => x,
+      ~ctx=Picker.Goal.writing_ctx(goal),
+      editor,
+    );
+
+  let ghost = (goal: Picker.Goal.t) =>
+    Picker.Ghost.mk(goal, ~selected=Picker.Goal.selected(goal));
+
+  /* The goal typed into the box, or None while it is empty or
+   * incomplete. */
+  let wanted = (editor: CodeEditable.Model.t): option(Exp.t) => {
+    let statics = CodeEditable.Model.get_statics(editor);
+    let rec complete = (e: Exp.t) =>
+      switch (Exp.term_of(e)) {
+      | EmptyHole
+      | MultiHole(_)
+      | Invalid(_) => false
+      | _ => List.for_all(~f=complete, Occurrence.children(e))
+      };
+    statics.error_ids == [] && complete(statics.term)
+      ? Some(statics.elaborated) : None;
+  };
+
+  /* The box's text, if it is a single name. */
+  let typed_name = (editor: CodeEditable.Model.t): option(string) =>
+    switch (Exp.term_of(CodeEditable.Model.get_statics(editor).term)) {
+    | Var(x) => Some(x)
+    | _ => None
+    };
+
+  /* The part of the goal selected, when it is less than all of it. */
+  let selected_part = (goal: Picker.Goal.t): option(Exp.t) =>
+    switch (Picker.Goal.selected(goal)) {
+    | Some(part) when !Id.equal(Exp.rep_id(part), Exp.rep_id(goal.written)) =>
+      Some(part)
+    | Some(_)
+    | None => None
+    };
+
+  /* How a step's resulting goal is shown in the box: with part of the
+   * goal selected, as what that part becomes, as the box's text is that
+   * part's replacement. The step changes only the node it acts on
+   * (`acts_on`, the whole goal when None), so the goal around that node is
+   * as it was in the result: the outer of the selected part and that node
+   * is at the same place in both, and what is there in the result is what
+   * the step made of it. */
+  let shown_result =
+      (goal: Picker.Goal.t, ~acts_on: option(Exp.t), result: Exp.t): Exp.t => {
+    let rec path = (id, e: Exp.t): option(list(int)) =>
+      Id.equal(Exp.rep_id(e), id)
+        ? Some([])
+        : List.find_mapi(Occurrence.children(e), ~f=(i, c) =>
+            path(id, c) |> Option.map(~f=p => [i, ...p])
+          );
+    let rec follow = (path, e: Exp.t): option(Exp.t) =>
+      switch (path) {
+      | [] => Some(e)
+      | [i, ...rest] =>
+        List.nth(Occurrence.children(e), i) |> Option.bind(~f=follow(rest))
+      };
+    let rec is_prefix = (a, b) =>
+      switch (a, b) {
+      | ([], _) => true
+      | ([x, ...a], [y, ...b]) => x == y && is_prefix(a, b)
+      | ([_, ..._], []) => false
+      };
+    let path_of = (node: Exp.t) => path(Exp.rep_id(node), goal.written);
+    let acted =
+      switch (acts_on) {
+      | Some(node) => path_of(node)
+      | None => Some([])
+      };
+    switch (Option.bind(selected_part(goal), ~f=path_of), acted) {
+    | (Some(selected), Some(acted)) =>
+      follow(is_prefix(acted, selected) ? acted : selected, result)
+      |> Option.value(~default=result)
+    | (Some(_), None)
+    | (None, _) => result
+    };
+  };
+
+  /* What the box's ghost shows: what Tab's step makes of the selected
+   * part, or of the goal with nothing selected. That is the ghost's own
+   * result already (`Picker.Ghost.mk`), unlike a use's, which is the
+   * whole goal and so goes through `shown_result`. */
+  let shown_ghost = (_goal: Picker.Goal.t, g: Picker.Ghost.t): Exp.t =>
+    g.result;
+
+  /* What the box's text asks for against `goal`: a search for it as a
+   * goal and the uses of every rule, or, when it names a rule, that
+   * rule's uses alone. With part of the goal selected, the text is that
+   * part's replacement, and the uses are those inside it. Suggestions
+   * already listed for the same rules and part are kept, unless the goal
+   * is new. */
+  let search =
+      (~new_goal=false, goal: Picker.Goal.t, box: Model.box): Model.box => {
+    let part = selected_part(goal);
+    let typed = wanted(box.editor);
+    let wanted =
+      switch (part) {
+      | Some(part) =>
+        Option.map(
+          ~f=
+            typed =>
+              Exp.map_term(
+                ~f_exp=
+                  (cont, e) =>
+                    Id.equal(Exp.rep_id(e), Exp.rep_id(part))
+                      ? typed : cont(e),
+                goal.written,
+              ),
+          wanted(box.editor),
+        )
+      | None => wanted(box.editor)
+      };
+    let at = Option.map(~f=Exp.rep_id, part);
+    let rule =
+      switch (typed_name(box.editor)) {
+      | Some(name)
+          when
+            List.Assoc.mem(StepSearch.names(goal), name, ~equal=String.equal) =>
+        Some(name)
+      | Some(_)
+      | None => None
+      };
+    {
+      ...box,
+      search:
+        rule == None
+          ? Option.map(
+              ~f=
+                wanted =>
+                  StepSearch.start(
+                    goal,
+                    ~selected=Option.both(at, typed),
+                    ~wanted,
+                  ),
+              wanted,
+            )
+          : None,
+      suggestions:
+        switch (box.suggestions) {
+        | _ when Model.is_empty(box) => None
+        | Some(suggestions)
+            when suggestions.rule == rule && suggestions.at == at && !new_goal =>
+          Some(suggestions)
+        | Some(_)
+        | None => Some(StepSearch.Suggestions.start(~rule, ~at))
+        },
+      chosen: None,
+      generation: box.generation + 1,
+      edits: box.edits + 1,
+      /* An empty box has nothing to hold back. */
+      paused: Model.is_empty(box),
+    };
+  };
+
+  /* What the box lists, at most eight, and which is highlighted: the
+   * one chosen with the arrows, or else the first completion, the first
+   * use of a rule named in full, or the use that gives the typed goal. */
+  let listing =
+      (goal: Picker.Goal.t, box: Model.box)
+      : (list(StepSearch.item), option(int)) => {
+    let items =
+      StepSearch.items(
+        goal,
+        ~typed_name=typed_name(box.editor),
+        box.suggestions,
+      )
+      |> ListUtil.take(8);
+    let gives_typed = (item: StepSearch.item) =>
+      switch (item, box.search) {
+      | (Use(use), Some(search)) =>
+        StepSearch.reaches(
+          goal,
+          StepSearch.comparable(use.result),
+          search.wanted,
+        )
+      | _ => false
+      };
+    /* The steps the search found to the typed goal, listed first unless a
+     * listed use already gives it: so a goal that also starts a name
+     * (`n`) can still be reached, by algebra say, with Enter. */
+    let reach =
+      switch (box.search) {
+      | Some({status: Found([_, ..._] as steps), _})
+          when !List.exists(items, ~f=gives_typed) => [
+          StepSearch.Reach(steps),
+        ]
+      | _ => []
+      };
+    let named =
+      switch (reach, items, box.suggestions) {
+      | ([_, ..._], _, _)
+      | ([], [Complete(_), ..._], _)
+      | ([], [_, ..._], Some({rule: Some(_), _})) => Some(0)
+      | ([], _, _) =>
+        List.findi(items, ~f=(_, item) => gives_typed(item))
+        |> Option.map(~f=fst)
+      };
+    let items = reach @ items |> ListUtil.take(8);
+    (
+      items,
+      switch (box.chosen) {
+      | Some(i) when i < List.length(items) => Some(i)
+      | Some(_)
+      | None => named
+      },
+    );
+  };
+
+  /* How long a slice of the search may run before the browser gets its
+   * turn. A slice ends only between candidates, so it can run over by
+   * one check. */
+  let slice_ms = 15.;
+
+  let new_box = (~settings, ~checking, goal: Picker.Goal.t): Model.box => {
+    tab: None,
+    editor:
+      CodeEditable.Model.mk(
+        Haz3lcore.Editor.Model.mk(Haz3lcore.Zipper.init(), ~root=Exp),
+      )
+      |> calculate_box(~settings, goal),
+    ghost: checking ? None : ghost(goal),
+    search: None,
+    suggestions: None,
+    chosen: None,
+    generation: 0,
+    edits: 0,
+    paused: true,
+  };
+
+  /* A box under a borrowed goal offers nothing: its offers would act on
+   * the wrong goal. */
+  let quiet = (box: Model.box): Model.box => {
+    ...box,
+    ghost: None,
+    search: None,
+    suggestions: None,
+    chosen: None,
+  };
+
+  /* The goal editor's decorations, for a row whose step acts on
+   * `acts_on`. The row's state itself when they are the same. */
+  let decorate = (~acts_on, local: Model.local): Model.local => {
+    let goal = local.goal;
+    let previewing =
+      switch (Option.map(~f=listing(goal), local.box)) {
+      | Some((items, Some(i))) =>
+        switch (List.nth(items, i)) {
+        | Some(Use(use)) => Some(Exp.rep_id(use.part))
+        | Some(Complete(_) | Reach(_))
+        | None => None
+        }
+      | Some((_, None))
+      | None => None
+      };
+    let deco =
+      StepperEditor.Deco.update(
+        ~syntax=goal.editor.editor.syntax,
+        {
+          next_steps: Picker.Goal.step_ids(goal),
+          refls: List.map(~f=Exp.rep_id, goal.refls),
+          acts_on,
+          selected: Option.map(~f=Exp.rep_id, selected_part(goal)),
+          previewing,
+        },
+        local.deco,
+      );
+    phys_equal(deco, local.deco)
+      ? local
+      : {
+        ...local,
+        deco,
+      };
+  };
+
+  let update =
+      (~settings: Settings.t, (key, action): t, model: Model.t)
+      : Updated.t(Model.t) =>
+    switch (Model.find(key, model)) {
+    | None => model |> Updated.raise_invalid_action
+    | Some(local) =>
+      open Updated;
+      let set = (local: Model.local) =>
+        Model.add(
+          key,
+          decorate(
+            ~acts_on=local.deco.marks.acts_on,
+            local.checking
+              ? {
+                ...local,
+                box: Option.map(~f=quiet, local.box),
+              }
+              : local,
+          ),
+          model,
+        );
+      let set_box = (box: Model.box) =>
+        set({
+          ...local,
+          box: Some(box),
+        });
+      switch (action, local.box) {
+      /* A changed selection changes what Tab takes, and what the box's
+       * text replaces. */
+      | (Goal(a), _) =>
+        let* editor =
+          CodeSelectable.Update.update(~settings, a, local.goal.editor);
+        let goal = {
+          ...local.goal,
+          editor,
+        };
+        let part = goal => Option.map(~f=Exp.rep_id, selected_part(goal));
+        set({
+          ...local,
+          goal,
+          box:
+            Option.map(
+              ~f=
+                (box: Model.box) => {
+                  let box = {
+                    ...box,
+                    ghost: ghost(goal),
+                  };
+                  part(goal) == part(local.goal) ? box : search(goal, box);
+                },
+              local.box,
+            ),
+        });
+      /* Step acts on the whole goal, so it drops a selection made to
+       * write a part's replacement. */
+      | (Tab(tab), Some(box)) =>
+        let (goal, box) =
+          switch (tab, selected_part(local.goal)) {
+          | (Step, Some(_)) =>
+            let unselected =
+              CodeSelectable.Update.update(
+                ~settings,
+                Unselect(None),
+                local.goal.editor,
+              );
+            let goal = {
+              ...local.goal,
+              editor: unselected.model,
+            };
+            (
+              goal,
+              search(
+                goal,
+                {
+                  ...box,
+                  ghost: ghost(goal),
+                },
+              ),
+            );
+          | (Write | Step, _) => (local.goal, box)
+          };
+        set({
+          ...local,
+          goal,
+          box:
+            Some({
+              ...box,
+              tab: Some(tab),
+            }),
+        })
+        |> return_quiet(~logged=true);
+      /* A changed text is searched for afresh. The box's text isn't part of
+       * the program, so typing in it isn't an edit of the cell, which would
+       * check the whole program again. */
+      | (BoxEditor(a), Some(box)) =>
+        let* editor = {
+          ...
+            CodeEditable.Update.update(
+              ~settings={
+                ...settings,
+                core: box_settings(local.goal, settings.core),
+              },
+              a,
+              box.editor,
+            ),
+          is_edit: false,
+        };
+        let editor =
+          calculate_box(~settings=settings.core, local.goal, editor);
+        let changed =
+          !
+            Exp.fast_equal_with_lexemes(
+              CodeEditable.Model.get_statics(box.editor).term,
+              CodeEditable.Model.get_statics(editor).term,
+            );
+        let box = {
+          ...box,
+          editor,
+        };
+        /* An empty box showing a ghost keeps its caret before the hole,
+         * where the ghost starts. */
+        let box =
+          Model.is_empty(box) && box.ghost != None
+            ? {
+              ...box,
+              editor:
+                CodeEditable.Update.update(
+                  ~settings,
+                  Perform(Move(Start)),
+                  box.editor,
+                ).
+                  model,
+            }
+            : box;
+        set_box(changed ? search(local.goal, box) : box);
+      /* The search first, then the suggestions. */
+      | (SearchSlice(generation), Some(box))
+          when generation == box.generation && Model.running(box) =>
+        let deadline = JsUtil.precise_timestamp() +. slice_ms;
+        let continue_ = () => JsUtil.precise_timestamp() < deadline;
+        set_box({
+          ...box,
+          search:
+            Option.map(
+              ~f=
+                (search: StepSearch.t) =>
+                  search.status == Searching
+                    ? StepSearch.run(~continue_, local.goal, search) : search,
+              box.search,
+            ),
+          suggestions:
+            Option.map(
+              ~f=StepSearch.Suggestions.run(~continue_, local.goal),
+              box.suggestions,
+            ),
+          generation: generation + 1,
+        })
+        |> return_quiet;
+      | (SearchSlice(_), _) => model |> return_quiet
+      | (Paused(edits), Some(box)) when edits == box.edits =>
+        set_box({
+          ...box,
+          paused: true,
+        })
+        |> return_quiet
+      | (Paused(_), _) => model |> return_quiet
+      | (Choose(chosen), Some(box)) =>
+        set_box({
+          ...box,
+          chosen,
+        })
+        |> return_quiet(~logged=true)
+      | (Complete(name), Some(box)) =>
+        let editor =
+          Haz3lcore.Parser.to_zipper(~root=Exp, name)
+          |> Option.value(~default=Haz3lcore.Zipper.init())
+          |> Haz3lcore.Editor.Model.mk(~root=Exp)
+          |> CodeEditable.Model.mk
+          |> calculate_box(~settings=settings.core, local.goal);
+        set_box(
+          search(
+            local.goal,
+            {
+              ...box,
+              editor,
+            },
+          ),
+        )
+        |> return(~is_edit=false, ~scroll=IfCaretVisible);
+      | (ToggleCondition(i), _) =>
+        set({
+          ...local,
+          expanded:
+            List.mem(local.expanded, i, ~equal=Int.equal)
+              ? List.filter(~f=(!=)(i), local.expanded)
+              : [i, ...local.expanded],
+        })
+        |> return_quiet(~logged=true)
+      | (Wrote(next), _) =>
+        {
+          ...model,
+          last_write:
+            Some({
+              from: local.goal,
+              next,
+              tab:
+                switch (local.box) {
+                | Some({tab, _}) => tab
+                | None => None
+                },
+            }),
+        }
+        |> return_quiet
+      | (Tab(_) | BoxEditor(_) | Choose(_) | Complete(_), None) =>
+        model |> raise_invalid_action
+      };
+    };
+
+  /* While a check runs, the rows of steps written since the last check
+   * have no goal. Each borrows the goal and scope of the row above it, or
+   * at the start of a chain those of the row written from, so that the
+   * chain keeps its rows, and its box, until the check lands. */
+  let borrowed =
+      (~written_from: option((Exp.t, SemanticCtx.t)), rows: list(Rows.t))
+      : list((Rows.key, (Exp.t, SemanticCtx.t))) => {
+    let rec chain = (above, rows: list(Rows.t)) =>
+      List.fold_left(
+        ~f=
+          ((acc, above), row: Rows.t) => {
+            let (here, acc) =
+              switch (row.goal, Rows.ctx(row), row.entry, above) {
+              | (Some(goal), Some(ctx), _, _) => (Some((goal, ctx)), acc)
+              | (_, _, None, Some(above)) => (
+                  Some(above),
+                  [(row.key, above), ...acc],
+                )
+              | (_, _, Some(_), _)
+              | (_, _, None, None) => (None, acc)
+              };
+            let nested =
+              switch (row.kind) {
+              | Step(Body(rows))
+              | Step(Focus(rows)) => chain(None, rows)
+              | Step(Leaf)
+              | Hole
+              | End => []
+              };
+            let below =
+              switch (row.entry) {
+              | Some({outgoing: Some(outgoing), ctx, _}) =>
+                Some((outgoing, ctx))
+              | Some({outgoing: None, _})
+              | None => here
+              };
+            (nested @ acc, below);
+          },
+        ~init=([], above == None ? written_from : above),
+        rows,
+      )
+      |> fst;
+    chain(None, rows);
+  };
+
+  /* The state for `rows`, rebuilt from the walk: a row carries over its
+   * last state, preparing its goal again only if the goal or the settings
+   * changed, and a row the walk doesn't reach is dropped with its state.
+   * A row with no goal has nothing to step, so no state, unless
+   * `checking` says a check will give it one. While `checking`, every
+   * row's offers wait for that check. */
+  let calculate =
+      (
+        ~settings: CoreSettings.t,
+        ~program: Picker.Program.t,
+        ~checking=false,
+        rows: list(Rows.t),
+        model: Model.t,
+      )
+      : Model.t => {
+    let borrowed =
+      checking
+        ? borrowed(
+            ~written_from=
+              Option.map(
+                ~f=(w: Model.write) => (w.from.written, w.from.ctx),
+                model.last_write,
+              ),
+            rows,
+          )
+        : [];
+    List.fold_left(
+      ~f=
+        (acc, row: Rows.t) => {
+          let source =
+            switch (
+              row.goal,
+              Rows.ctx(row),
+              List.Assoc.find(borrowed, row.key, ~equal=Poly.equal),
+            ) {
+            | (Some(written), Some(ctx), _) =>
+              Some((written, ctx, checking))
+            | (_, _, Some((written, ctx))) => Some((written, ctx, true))
+            | (_, _, None) => None
+            };
+          switch (source) {
+          | Some((written, ctx, checking)) =>
+            /* A box carries its text over to its row's new goal, and
+             * searches again from it. */
+            let with_goal = (local: Model.local, goal): Model.local => {
+              ...local,
+              goal,
+              checking,
+              box:
+                Option.map(
+                  ~f=
+                    (box: Model.box) => {
+                      let editor = calculate_box(~settings, goal, box.editor);
+                      checking
+                        ? quiet({
+                            ...box,
+                            editor,
+                          })
+                        : search(
+                            ~new_goal=true,
+                            goal,
+                            {
+                              ...box,
+                              editor,
+                              ghost: ghost(goal),
+                            },
+                          );
+                    },
+                  local.box,
+                ),
+            };
+            let local: Model.local =
+              switch (Model.find(row.key, model)) {
+              | Some(local)
+                  when Picker.Goal.is_for(local.goal, ~program, ~ctx, written) =>
+                let goal = {
+                  ...local.goal,
+                  ctx,
+                  program,
+                };
+                switch (
+                  CoreSettings.eq_ignoring_stepper_modals(
+                    goal.settings,
+                    settings,
+                  ),
+                  local.checking == checking,
+                ) {
+                | (true, true) when phys_equal(ctx, local.goal.ctx) => local
+                | (true, true) => {
+                    ...local,
+                    goal,
+                  }
+                | (true, false) => with_goal(local, goal)
+                | (false, _) =>
+                  with_goal(local, Picker.Goal.rebuild(~settings, goal))
+                };
+              | Some(local) =>
+                with_goal(
+                  local,
+                  Picker.Goal.mk(~settings, ~program, ~ctx, written),
+                )
+              | None =>
+                /* A borrowed goal is usually the one written from, whose
+                 * preparation can be reused. */
+                let goal: Picker.Goal.t =
+                  switch (model.last_write) {
+                  | Some({from, _})
+                      when
+                        checking
+                        && Picker.Goal.is_for(from, ~program, ~ctx, written)
+                        && CoreSettings.eq_ignoring_stepper_modals(
+                             from.settings,
+                             settings,
+                           ) => {
+                      ...from,
+                      ctx,
+                      program,
+                    }
+                  | Some(_)
+                  | None => Picker.Goal.mk(~settings, ~program, ~ctx, written)
+                  };
+                {
+                  goal,
+                  box: None,
+                  expanded: [],
+                  checking,
+                  deco:
+                    StepperEditor.Deco.mk(
+                      ~syntax=goal.editor.editor.syntax,
+                      StepperEditor.Deco.no_marks,
+                    ),
+                };
+              };
+            /* A row keeps its key when the steps after it change whether a
+             * step can be written there. */
+            let local =
+              switch (row.continues, local.box) {
+              | (true, None) =>
+                let tab =
+                  switch (model.last_write) {
+                  | Some({next, tab, _}) when next == row.key => tab
+                  | Some(_)
+                  | None => None
+                  };
+                let box = {
+                  ...new_box(~settings, ~checking, local.goal),
+                  tab,
+                };
+                {
+                  ...local,
+                  box: Some(checking ? quiet(box) : box),
+                };
+              | (false, Some(_)) => {
+                  ...local,
+                  box: None,
+                }
+              | (true, Some(_))
+              | (false, None) => local
+              };
+            Model.add(
+              row.key,
+              decorate(~acts_on=Picker.Goal.acts_on(local.goal, row), local),
+              acc,
+            );
+          | None => acc
+          };
+        },
+      ~init={
+        ...Model.init,
+        last_write: checking ? model.last_write : None,
+      },
+      Rows.all(rows),
+    )
+    |> (
+      after => {
+        Drawn.prune(~before=model, ~after);
+        after;
+      }
+    );
+  };
+};
+
+module Focus = {
+  /* Which sub-editor of a step: a form's argument. */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type slot =
+    | Arg;
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t =
+    | Goal(Rows.key)
+    /* A row's write box. */
+    | Box(Rows.key)
+    /* A sub-editor onto the proof text (SubEditor), by its step's id. Its
+     * caret is the backing editor's, so this only says which one has
+     * focus. */
+    | Splice(Id.t, slot);
+
+  /* The box where the proof goes on once `steps` are written in a chain:
+   * the first hole they leave, or the row after the last of them. The
+   * steps keep their ids through the write's reparse, so the key is known
+   * before that row exists. */
+  let after_write = (steps: list(Proof.t)): option(Rows.key) => {
+    let rec first_hole = (p: Proof.t) =>
+      switch (p.term) {
+      | EmptyHole => Some(p)
+      | _ => List.find_map(~f=first_hole, Proof.children(p))
+      };
+    switch (List.find_map(~f=first_hole, steps), ListUtil.last_opt(steps)) {
+    | (Some(hole), _) => Some((Proof.rep_id(hole), Incoming))
+    | (None, Some(last)) => Some((Proof.rep_id(last), Outgoing))
+    | (None, None) => None
+    };
+  };
+
+  open Cursor;
+
+  let get_cursor_info =
+      (~inject: Update.t => Ui_effect.t(unit), ~focus: t, model: Model.t)
+      : cursor(Update.t) =>
+    switch (focus) {
+    | Goal(key) =>
+      switch (Model.find(key, model)) {
+      | Some(local) =>
+        let+ ci =
+          CodeSelectable.Selection.get_cursor_info(
+            ~inject=a => inject((key, Goal(a))),
+            ~selection=(),
+            local.goal.editor,
+          );
+        (key, Update.Goal(ci));
+      | None => empty
+      }
+    | Box(key) =>
+      switch (Model.find(key, model)) {
+      | Some({box: Some({editor, _}), _}) =>
+        let+ ci =
+          CodeEditable.Selection.get_cursor_info(
+            ~inject=a => inject((key, BoxEditor(a))),
+            ~selection=(),
+            editor,
+          );
+        (key, Update.BoxEditor(ci));
+      | Some({box: None, _})
+      | None => empty
+      }
+    | Splice(_) => empty
+    };
+};
+
+module View = {
+  /* The row's justification: the step's keyword, or the cited equality's
+   * name. A one-step focus is drawn as its step. */
+  let rec justification = (step: Proof.t): string =>
+    switch (step.term) {
+    | AxiomStep({equality, direction, _}) =>
+      (direction == Left ? "← " : "")
+      ++ (ProofSyntax.exp_to_name(equality) |> Option.value(~default=""))
+    | EvalStep => "step"
+    | Focus(_) =>
+      Rows.single_step(step)
+      |> Option.value_map(~default="focus", ~f=justification)
+    | Forall(_) => "forall"
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_)
+    | Seq(_)
+    | Parens(_) => ""
+    };
+
+  open WebUtil;
+
+  type event =
+    | MakeActive(Focus.t)
+    | HideStepper
+    /* Focus leaves the stepper for the editor holding the program. */
+    | ReturnToEditor;
+
+  let code = (~globals: Globals.t, any: Any.t) =>
+    CodeViewable.view_any(
+      ~globals,
+      ~settings=ProofMarkView.code_view_settings(globals.settings.core),
+      any,
+    );
+
+  /* A dashed arrow from just under a part of a goal, `start` pixels from
+   * the goal's first column, down and right to the middle of a box below,
+   * `end_` pixels in: the write box's, and a focus's. */
+  let curved_arrow = (~start: float, ~end_: float) =>
+    Node.create_svg(
+      "svg",
+      ~attrs=[
+        Attr.classes(["write-arrow"]),
+        Attr.create("width", sprintf("%.0f", end_ +. 2.)),
+        Attr.create("height", "62"),
+      ],
+      [
+        Node.create_svg(
+          "path",
+          ~attrs=[
+            Attr.create(
+              "d",
+              sprintf(
+                "M %.1f 0 C %.1f 45, %.1f 55, %.1f 55 M %.1f 50 L %.1f 55 L %.1f 60",
+                start,
+                start,
+                start +. 10.,
+                end_,
+                end_ -. 6.,
+                end_,
+                end_ -. 6.,
+              ),
+            ),
+          ],
+          [],
+        ),
+      ],
+    );
+
+  /* One row's chrome: the goal it starts from, then the step to the next
+   * row. A plain step is the line between the two rows, with its lozenge
+   * (the justification and a delete button) on it. A step with goals of
+   * its own, or with side conditions shown open, opens its line into a
+   * block holding them, with the lozenge on the block's top edge.
+   *
+   * The same syntax always takes the same space, so status never moves the
+   * proof (no scroll jumps). It shows only on the lozenge, by its border,
+   * and as a popup above it, hidden until the lozenge is clicked, holding
+   * the message and any detail. */
+  module Row = {
+    /* A lozenge: a step's justification, or a case's keyword. With
+     * something to explain it reads as a button, and clicking it opens a
+     * popup above it. The popup sits inside the focusable wrapper, so a
+     * click on a repair button keeps focus within it (`:focus-within`
+     * holds) and lands before the popup hides. */
+    let lozenge = (~popup: list(Node.t), label: Node.t) =>
+      switch (popup) {
+      | [] => div_c("step-justification-wrap", [label])
+      | _ =>
+        Node.div(
+          ~attrs=[
+            Attr.classes(["step-justification-wrap", "has-popup"]),
+            Attr.create("tabindex", "0"),
+          ],
+          [div_c("step-error-popup", popup), label],
+        )
+      };
+
+    let view =
+        (
+          ~globals: Globals.t,
+          ~status: Rows.Status.t,
+          /* Off for a row with no goal to show: hidden rather than
+           * removed, so the text stays aligned. */
+          ~show_equiv: bool,
+          /* The step above is broken, so the checker passed its goal
+           * through unchanged: drawn faded, as a goal nothing has reached. */
+          ~after_broken: bool=false,
+          /* Why a blocked row has no goal. */
+          ~blocked_note: string="Waiting on the step above.",
+          /* The goal is what a form's body has still to prove: drawn
+           * faded, with `≡?`. */
+          ~pending: bool=false,
+          /* The program is being checked again: drawn faded if the check
+           * takes a while. */
+          ~checking: bool=false,
+          ~delete: option(Ui_effect.t(unit)),
+          ~editor_view: Node.t,
+          ~justification: Node.t,
+          /* Collapsed side conditions, drawn left of the lozenge. */
+          ~dots: list(Node.t)=[],
+          /* The sections of the step's block, if it has one. */
+          ~block: option(list(Node.t))=None,
+          (),
+        ) => {
+      let (row_classes, popup_body) =
+        switch (status) {
+        | Clean => (["ok"], [])
+        | Pending => (["pending"], [])
+        | Incomplete => (["incomplete"], [])
+        | Broken(mark) => (
+            ["broken"],
+            ProofMarkView.message(~globals, mark),
+          )
+        | Blocked => (["blocked"], [Node.text(blocked_note)])
+        };
+      let justification = lozenge(~popup=popup_body, justification);
+      let delete_button =
+        switch (delete) {
+        | Some(d) => [
+            Widgets.button(
+              ~clss=["step-delete"],
+              ~tooltip="Delete this step",
+              Icons.trash,
+              _ =>
+              d
+            ),
+          ]
+        | None => []
+        };
+      let transition =
+        div_c("step-transition", dots @ [justification] @ delete_button);
+      let display = transition_in_display =>
+        div_c(
+          "step-display",
+          [
+            Node.div(
+              ~attrs=[
+                Attr.classes(
+                  ["equiv"] @ (show_equiv ? [] : ["equiv-hidden"]),
+                ),
+              ],
+              [Node.text(pending ? "≡?" : "≡")],
+            ),
+            div_c("step-output", [editor_view]),
+          ]
+          @ transition_in_display,
+        );
+      let row_classes =
+        row_classes
+        @ (pending || checking ? ["goal-pending"] : [])
+        @ (after_broken ? ["after-broken"] : [])
+        @ (checking ? ["checking"] : []);
+      switch (block) {
+      | None => [
+          Node.div(
+            ~attrs=[Attr.classes(["step-border"] @ row_classes)],
+            [display([transition])],
+          ),
+        ]
+      | Some(sections) => [
+          Node.div(
+            ~attrs=[
+              Attr.classes(["step-border", "has-block"] @ row_classes),
+            ],
+            [display([]), div_c("step-block", [transition] @ sections)],
+          ),
+        ]
+      };
+    };
+
+    /* A row drawn for reading only, with no step below it. */
+    let quiet = (~clss, ~equiv, content) =>
+      Node.div(
+        ~attrs=[Attr.classes(["step-border", clss])],
+        [div_c("step-display", [equiv] @ content)],
+      );
+
+    let equiv_hidden = () =>
+      Node.div(
+        ~attrs=[Attr.classes(["equiv", "equiv-hidden"])],
+        [Node.text("≡")],
+      );
+
+    /* The `true` a chain aims at. */
+    /* The `true` a step reaches when its arms take its goal over. */
+    let reached_true = (~globals) =>
+      quiet(
+        ~clss="split-true",
+        ~equiv=div_c("equiv", [Node.text("≡")]),
+        [
+          div_c(
+            "step-output",
+            [code(~globals, Exp(Exp.fresh(Atom(Bool(true)))))],
+          ),
+        ],
+      );
+
+    let target = (~globals) =>
+      quiet(
+        ~clss="target-step",
+        ~equiv=div_c("equiv", [Node.text("≡?")]),
+        [
+          div_c(
+            "step-output",
+            [code(~globals, Exp(Exp.fresh(Atom(Bool(true)))))],
+          ),
+        ],
+      );
+  };
+
+  /* A side condition: a circle on a line, which opens into a section
+   * holding a read-only stepper from its goal to `true`. A closed one
+   * shows how the checker closed it. A step's circles sit on its line. */
+  module Condition = {
+    /* The circle's icon and the section's label. */
+    let kind = (kind: Obligation.kind): (string, string) =>
+      switch (kind) {
+      | Definedness => ("÷", "definedness")
+      | Premise => ("⇒", "premise")
+      };
+
+    let dot = (~toggle: Ui_effect.t(unit), ob: Obligation.t) => {
+      let (icon, label) = kind(ob.kind);
+      let unproven = Obligation.is_pending(ob);
+      Node.div(
+        ~attrs=[
+          Attr.classes(["condition-dot"] @ (unproven ? ["unproven"] : [])),
+          Attr.title(
+            "Side condition, "
+            ++ label
+            ++ (unproven ? ", unproven" : "")
+            ++ ". Click to show it.",
+          ),
+          Attr.on_click(_ => toggle),
+        ],
+        [Node.text(icon)],
+      );
+    };
+
+    let view =
+        (~globals: Globals.t, ~toggle: Ui_effect.t(unit), ob: Obligation.t) => {
+      let (_, label) = kind(ob.kind);
+      let code = code(~globals);
+      let goal = ob.goal;
+      let truth = Exp.fresh(Atom(Bool(true)));
+      /* Closed by evaluating it or citing a fact, so the step acts on all
+       * of the goal. */
+      let closed = justification =>
+        Row.view(
+          ~globals,
+          ~status=Clean,
+          ~show_equiv=true,
+          ~delete=None,
+          ~editor_view=div_c("step-acts-on-whole", [code(Exp(goal))]),
+          ~justification=Node.text(justification),
+          (),
+        )
+        @ [
+          Row.quiet(
+            ~clss="condition-closed",
+            ~equiv=div_c("equiv", [Node.text("≡")]),
+            [div_c("step-output", [code(Exp(truth))])],
+          ),
+        ];
+      let rows =
+        switch (ob.discharge, Obligation.remote_fact(ob)) {
+        | (Remote(_), Some((name, _))) => closed(name)
+        | (Remote(_), None) => closed("a fact in scope")
+        | (Evaluated, _) => closed("by evaluation")
+        /* TODO: a `?` here holds a write box once a side condition can be
+         * proved in place (`with <condition> by <proof>`). */
+        | (Pending, _) => [
+            Row.quiet(
+              ~clss="condition-goal",
+              ~equiv=div_c("equiv", [Node.text("≡")]),
+              [div_c("step-output", [code(Exp(goal))])],
+            ),
+            Row.quiet(
+              ~clss="condition-missing",
+              ~equiv=Row.equiv_hidden(),
+              [
+                div_c("step-unknown", [Node.text("?")]),
+                div_c("condition-hint", [Node.text("Not proven yet.")]),
+              ],
+            ),
+            Row.target(~globals),
+          ]
+        };
+      div_c(
+        "step-section condition",
+        [
+          Node.div(
+            ~attrs=[
+              Attr.classes(["step-section-bar"]),
+              Attr.title("Click to collapse"),
+              Attr.on_click(_ => toggle),
+            ],
+            [Node.text(label)],
+          ),
+          div_c("step-slot", [div_c("stepper cell-result", rows)]),
+        ],
+      );
+    };
+  };
+
+  /* Runs the write box's search a slice at a time. Each render of a new
+   * generation of a running search asks for one more slice, after the
+   * browser has had its turn, so typing never waits on the search. A new
+   * search waits a moment first, in case the user is still typing. */
+  module SearchSlices = {
+    module Spec = {
+      module State = Unit;
+      module Input = {
+        type t = {
+          generation: int,
+          fresh: bool,
+          slice: Ui_effect.t(unit),
+        };
+        let sexp_of_t = (input: t) =>
+          Sexplib0.Sexp.Atom(string_of_int(input.generation));
+        let combine = (_, latest) => latest;
+      };
+      let ask = (input: Input.t) =>
+        JsUtil.delay(input.fresh ? 150. : 0., () =>
+          Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(input.slice)
+        );
+      let init = (_, _) => ();
+      let on_mount = (input, (), _) => ask(input);
+      let update = (~old_input: Input.t, ~new_input: Input.t, (), _) =>
+        if (old_input.generation != new_input.generation) {
+          ask(new_input);
+        };
+      let destroy = (_, (), _) => ();
+    };
+    include Virtual_dom.Vdom.Attr.Hooks.Make(Spec);
+  };
+
+  /* Tells the box when typing has paused: 500 ms after its last edit. */
+  module Pause = {
+    module Spec = {
+      module State = Unit;
+      module Input = {
+        type t = {
+          edits: int,
+          paused: Ui_effect.t(unit),
+        };
+        let sexp_of_t = (input: t) =>
+          Sexplib0.Sexp.Atom(string_of_int(input.edits));
+        let combine = (_, latest) => latest;
+      };
+      let wait = (input: Input.t) =>
+        JsUtil.delay(500., () =>
+          Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(
+            input.paused,
+          )
+        );
+      let init = (_, _) => ();
+      let on_mount = (input, (), _) => wait(input);
+      let update = (~old_input: Input.t, ~new_input: Input.t, (), _) =>
+        if (old_input.edits != new_input.edits) {
+          wait(new_input);
+        };
+      let destroy = (_, (), _) => ();
+    };
+    include Virtual_dom.Vdom.Attr.Hooks.Make(Spec);
+  };
+
+  /* Gives the focused box DOM focus when it is drawn or starts showing its
+   * editor, unless DOM focus is already there. A write moves focus to a
+   * box drawn only after the write's reparse, under a new key, which
+   * nothing else would focus. */
+  module DomFocus = {
+    module Spec = {
+      module State = Unit;
+      module Input = {
+        type t = {
+          focused: bool,
+          key: Rows.key,
+          /* Whether the box shows its editor, which takes focus from the
+           * box when it appears. */
+          editing: bool,
+        };
+        let sexp_of_t = (input: t) =>
+          Sexplib0.Sexp.Atom(
+            Id.to_string(fst(input.key))
+            ++ string_of_bool(input.focused)
+            ++ string_of_bool(input.editing),
+          );
+        let combine = (_, latest) => latest;
+      };
+      let take = (elem: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) =>
+        JsUtil.delay(
+          0.,
+          () => {
+            open Js_of_ocaml;
+            /* The Step tab has no editor, so the box itself takes focus. */
+            let target =
+              Js.Opt.get(elem##querySelector(Js.string(".code-editor")), () =>
+                elem
+              );
+            let inside =
+              switch (Js.Opt.to_option(Dom_html.document##.activeElement)) {
+              | Some(active) =>
+                Js.to_bool(
+                  Js.Unsafe.meth_call(
+                    target,
+                    "contains",
+                    [|Js.Unsafe.inject(active)|],
+                  ),
+                )
+              | None => false
+              };
+            if (!inside) {
+              Js.Unsafe.meth_call(
+                target,
+                "focus",
+                [|
+                  Js.Unsafe.obj([|
+                    ("preventScroll", Js.Unsafe.inject(Js._true)),
+                  |]),
+                |],
+              );
+            };
+          },
+        );
+      let init = (_, _) => ();
+      let on_mount = (input: Input.t, (), elem) =>
+        if (input.focused) {
+          take(elem);
+        };
+      let update = (~old_input: Input.t, ~new_input: Input.t, (), elem) =>
+        if (new_input.focused
+            && (
+              !old_input.focused
+              || old_input.key != new_input.key
+              || old_input.editing != new_input.editing
+            )) {
+          take(elem);
+        };
+      let destroy = (_, (), _) => ();
+    };
+    include Virtual_dom.Vdom.Attr.Hooks.Make(Spec);
+  };
+
+  /* The write box, under the goal of an unfinished chain, with its tabs
+   * above it. */
+  module Box = {
+    let label = (tab: Model.tab) =>
+      switch (tab) {
+      | Write => "Write"
+      | Step => "Step"
+      };
+
+    /* The tab the user picked, or the stepper's default, its first. */
+    let current = (~tabs: list(Model.tab), box: Model.box): Model.tab =>
+      switch (box.tab, tabs) {
+      | (Some(tab), _) when List.mem(tabs, tab, ~equal=Poly.equal) => tab
+      | (_, [first, ..._]) => first
+      | (_, []) => Write
+      };
+
+    /* The first and last columns of the goal's selected part, on its
+     * first line. */
+    let columns = (goal: Picker.Goal.t): option((int, int)) => {
+      open OptUtil.Syntax;
+      let editor = goal.editor.editor;
+      let measured = Haz3lcore.CachedSyntax.measured(editor.syntax);
+      let segment = editor.state.zipper.selection.content;
+      let* first = ListUtil.hd_opt(segment);
+      let+ last = ListUtil.last_opt(segment);
+      let start =
+        Haz3lcore.Measured.find_p(~msg="Box.columns", first, measured).origin;
+      let end_ =
+        Haz3lcore.Measured.find_p(~msg="Box.columns", last, measured).last;
+      (start.col, end_.row == start.row ? end_.col : start.col + 1);
+    };
+
+    /* A use's step, as written: `rewrite name` or `rewriteleft name`. */
+    let rule_label = (step: Proof.t) =>
+      switch (Rows.single_step(step) |> Option.value(~default=step)) {
+      | {term: AxiomStep({direction, equality, _}), _} =>
+        (direction == Left ? "rewriteleft " : "rewrite ")
+        ++ (ProofSyntax.exp_to_name(equality) |> Option.value(~default=""))
+      | _ => ""
+      };
+
+    /* What the box's search says: still looking until it has finished
+     * and typing has paused, so a half-typed goal never shows red. */
+    let verdict = (box: Model.box): option(StepSearch.status) =>
+      switch (box.search) {
+      | Some({status: NotFound, _}) when !box.paused => Some(Searching)
+      | Some({status, _}) => Some(status)
+      | None => None
+      };
+
+    let keycap = name => div_c("box-key", [Node.text(name)]);
+
+    /* A key with no modifiers held. */
+    let plain = (name, key: Key.t) =>
+      switch (key) {
+      | {key: D(k), shift: Up, meta: Up, ctrl: Up, alt: Up, _} =>
+        String.equal(k, name)
+      | _ => false
+      };
+
+    let view =
+        (
+          ~globals: Globals.t,
+          ~key: Rows.key,
+          /* The first is the stepper's default. */
+          ~tabs: list(Model.tab),
+          ~inject: Update.action => Ui_effect.t(unit),
+          ~write: Picker.pick => Ui_effect.t(unit),
+          /* Writes the steps the search found, one row each. */
+          ~write_steps: list(Proof.t) => Ui_effect.t(unit),
+          ~take_focus: Ui_effect.t(unit),
+          ~focused: bool,
+          /* Escape takes focus out of the box. */
+          ~escape: Ui_effect.t(unit),
+          /* The columns of the goal's selected part, when the box writes
+           * its replacement: the box moves right of it, with an arrow
+           * from it. */
+          ~replacing: option((int, int)),
+          box: Model.box,
+          goal: Picker.Goal.t,
+        )
+        : Node.t => {
+      let tab = current(~tabs, box);
+      let code = (e: Exp.t) => code(~globals, Exp(e));
+      let tab_bar =
+        div_c(
+          "box-tabs",
+          List.map(
+            ~f=
+              t =>
+                Node.div(
+                  ~attrs=[
+                    Attr.classes(["box-tab"] @ (t == tab ? ["on"] : [])),
+                    Attr.on_click(_ => inject(Tab(t))),
+                  ],
+                  [Node.text(label(t))],
+                ),
+            tabs,
+          ),
+        );
+      let input = () => {
+        let empty = Model.is_empty(box);
+        let ghost = empty ? box.ghost : None;
+        let found =
+          switch (box.search) {
+          | Some({status: Found([_, ..._] as steps), _}) => Some(steps)
+          | Some({status: Found([]) | Searching | NotFound, _})
+          | None => None
+          };
+        let (items, highlighted) = Update.listing(goal, box);
+        let take = (item: StepSearch.item) =>
+          switch (item) {
+          | Complete(name) => inject(Complete(name))
+          | Use(use) => write_steps([use.step])
+          | Reach(steps) => write_steps(steps)
+          };
+        let highlighted_item =
+          Option.bind(highlighted, ~f=i => List.nth(items, i));
+        let count = List.length(items);
+        let keys = (key: Key.t) =>
+          switch (ghost, highlighted_item, found) {
+          | (Some(ghost), _, _) when plain("Tab", key) =>
+            Some(write(ghost.pick))
+          | (_, Some(Complete(name)), _) when plain("Tab", key) =>
+            Some(inject(Complete(name)))
+          | (_, Some(item), _) when plain("Tab", key) => Some(take(item))
+          /* Tab never leaves the box, so that pressing it again while the
+           * proof is rechecked doesn't walk into the page. */
+          | _ when plain("Tab", key) => Some(Ui_effect.Ignore)
+          | _ when plain("Escape", key) => Some(escape)
+          /* The arrows choose among the items, and so don't move between
+           * the box's lines while there are any. */
+          | _ when plain("ArrowDown", key) && count > 0 =>
+            let next =
+              Option.value_map(highlighted, ~default=0, ~f=i => i + 1);
+            Some(inject(Choose(Some(min(next, count - 1)))));
+          | _ when plain("ArrowUp", key) && count > 0 =>
+            Some(
+              inject(
+                Choose(
+                  switch (highlighted) {
+                  | Some(i) when i > 0 => Some(i - 1)
+                  | Some(_)
+                  | None => None
+                  },
+                ),
+              ),
+            )
+          | (_, Some(item), _) when plain("Enter", key) =>
+            Some(take(item))
+          | (_, None, Some(steps)) when plain("Enter", key) =>
+            Some(write_steps(steps))
+          /* With nothing found, Enter does nothing. Shift+Enter still
+           * breaks the line. */
+          | _ when plain("Enter", key) => Some(Ui_effect.Ignore)
+          | _ => None
+          };
+        let editor =
+          CodeEditable.View.view(
+            ~globals,
+            ~signal=
+              fun
+              | MakeActive => take_focus,
+            ~edit_mode=
+              EditMode.Editable({
+                inject: a => inject(BoxEditor(a)),
+                escape: _ => Ui_effect.Ignore,
+                take_focus: _ => Ui_effect.Ignore,
+                focus: focused ? Some() : None,
+              }),
+            ~dynamics=Dynamics.Map.empty,
+            ~keys,
+            box.editor,
+          );
+        let named =
+          switch (Update.typed_name(box.editor)) {
+          | Some(name) =>
+            List.Assoc.find(
+              StepSearch.names(goal),
+              name,
+              ~equal=String.equal,
+            )
+            |> Option.map(~f=kind =>
+                 switch (kind) {
+                 | `Scope => "a fact in scope"
+                 | `Axiom => "an axiom"
+                 }
+               )
+          | None => None
+          };
+        let (ghost, hint) =
+          switch (ghost, named, verdict(box)) {
+          | (Some(g), _, _) => (
+              [div_c("box-ghost", [code(Update.shown_ghost(goal, g))])],
+              [keycap("Tab"), Node.text(g.rule)],
+            )
+          | (None, Some(kind), _) => ([], [Node.text(kind)])
+          | (None, None, Some(Found([_, ..._]))) => (
+              [],
+              [keycap("Enter")],
+            )
+          | (None, None, Some(NotFound)) => (
+              [],
+              /* No Enter keycap: with nothing found, Enter does nothing. */
+              [
+                div_c(
+                  "box-hint-none",
+                  [Node.text("nothing proves this step")],
+                ),
+              ],
+            )
+          | (None, None, Some(Found([]))) => (
+              [],
+              [Node.text("the goal already")],
+            )
+          | (None, None, Some(Searching) | None) => ([], [])
+          };
+        let slices =
+          Model.running(box)
+            ? Attr.create_hook(
+                "write-box-search",
+                SearchSlices.create({
+                  generation: box.generation,
+                  fresh:
+                    switch (box.search) {
+                    | Some(search) =>
+                      search.checks == 0 && search.expanding == None
+                    | None => false
+                    },
+                  slice: inject(SearchSlice(box.generation)),
+                }),
+              )
+            : Attr.empty;
+        let item = (i, item: StepSearch.item) =>
+          Node.div(
+            ~attrs=[
+              Attr.classes(
+                ["box-item"] @ (highlighted == Some(i) ? ["on"] : []),
+              ),
+              Attr.on_click(_ => Ui_effect.Many([take_focus, take(item)])),
+            ],
+            switch (item) {
+            | Complete(name) => [
+                code(Exp.fresh(Var(name))),
+                div_c(
+                  "box-item-note",
+                  [
+                    Node.text(
+                      switch (
+                        List.Assoc.find(
+                          StepSearch.names(goal),
+                          name,
+                          ~equal=String.equal,
+                        )
+                      ) {
+                      | Some(`Axiom) => "axiom"
+                      | Some(`Scope)
+                      | None => "in scope"
+                      },
+                    ),
+                  ],
+                ),
+              ]
+            | Reach(steps) => [
+                switch (Update.wanted(box.editor)) {
+                | Some(typed) => code(typed)
+                | None => Node.none
+                },
+                div_c(
+                  "box-item-rule",
+                  [
+                    Node.text(
+                      String.concat(
+                        ~sep=" · ",
+                        List.map(~f=justification, steps),
+                      ),
+                    ),
+                  ],
+                ),
+              ]
+            | Use(use) => [
+                code(
+                  Update.shown_result(
+                    goal,
+                    ~acts_on=Some(use.part),
+                    use.result,
+                  ),
+                ),
+                div_c("box-item-rule", [Node.text(rule_label(use.step))]),
+              ]
+            },
+          );
+        [
+          Node.div(
+            ~attrs=[
+              Attr.classes(["box-input"]),
+              slices,
+              box.paused
+                ? Attr.empty
+                : Attr.create_hook(
+                    "write-box-pause",
+                    Pause.create({
+                      edits: box.edits,
+                      paused: inject(Paused(box.edits)),
+                    }),
+                  ),
+            ],
+            [
+              Node.div(
+                ~attrs=[
+                  Attr.classes(["box-editor"] @ (empty ? ["empty"] : [])),
+                ],
+                [editor] @ ghost,
+              ),
+              div_c("box-hint", hint),
+            ],
+          ),
+        ]
+        @ (
+          items == [] ? [] : [div_c("box-items", List.mapi(~f=item, items))]
+        );
+      };
+      /* In pixels from the goal's first column, which the box's text
+       * lines up with. The arrow starts just under the goal and ends at
+       * the middle of the box's input, 55px further down. */
+      let (shift, arrow) =
+        switch (replacing) {
+        | Some((left, right)) =>
+          let col = c => float_of_int(c) *. globals.font_metrics.col_width;
+          let start = (col(left) +. col(right)) /. 2.;
+          let end_ = col(right) +. 10.;
+          (
+            [Attr.create("style", sprintf("--shift: %.1fpx", end_ +. 4.))],
+            [curved_arrow(~start, ~end_)],
+          );
+        | None => ([], [])
+        };
+      /* Keys the box's editor doesn't get: one that arrives before the
+       * click into the box has made it the focused editor, and any on the
+       * Step tab, which has no editor. Typing there switches to Write. */
+      let outer_keys =
+        focused && tab != Step
+          ? Attr.empty
+          : Key.listener(~f=key =>
+              switch (key) {
+              | {key: D(text), meta: Up, ctrl: Up, alt: Up, _}
+                  when String.length(text) == 1 =>
+                Ui_effect.Many([
+                  Virtual_dom.Vdom.Effect.Prevent_default,
+                  Virtual_dom.Vdom.Effect.Stop_propagation,
+                  inject(Tab(Write)),
+                  take_focus,
+                  inject(BoxEditor(Perform(Insert(text)))),
+                ])
+              | _ when focused && plain("Escape", key) => escape
+              | _ when focused && plain("Tab", key) => Virtual_dom.Vdom.Effect.Prevent_default
+              | _ => Ui_effect.Ignore
+              }
+            );
+      Node.div(
+        ~attrs=
+          [
+            Attr.classes(
+              ["write-box"] @ (replacing == None ? [] : ["replacing"]),
+            ),
+            outer_keys,
+            Attr.create_hook(
+              "write-box-focus",
+              DomFocus.create({
+                focused,
+                key,
+                editing: tab == Write,
+              }),
+            ),
+            ...shift,
+          ]
+          @ (tab == Step ? [Attr.tabindex(-1)] : []),
+        arrow
+        @ [
+          tab_bar,
+          div_c(
+            "box-body",
+            switch (tab) {
+            | Write => input()
+            | Step => []
+            },
+          ),
+        ],
+      );
+    };
+  };
+
+  let view =
+      (
+        ~globals: Globals.t,
+        ~signal: event => Ui_effect.t(unit),
+        ~inject: Update.t => Ui_effect.t(unit),
+        ~selected: option(Focus.t),
+        ~is_toplevel: bool,
+        /* Writes a patch into the proof text. */
+        ~edit_syntax: Picker.Patches.patch => Ui_effect.t(unit),
+        /* The editor holding the proof text, which the sub-editors splice
+         * into. */
+        ~backing: CodeEditable.Channel.t,
+        ~proof_map: ProofMap.t,
+        proof: Proof.t,
+        model: Model.t,
+      )
+      : list(Node.t) => {
+    let take_focus = f => signal(MakeActive(f));
+    /* A refuted theorem's proof can't go on, so its rows offer no write
+     * box (`Rows.of_theorem`) and its chains aim at nothing. */
+    let refuted =
+      !is_toplevel
+      && ProofMap.full_status_of_proof(proof_map, proof) == Refuted;
+    let focused = f => selected == Some(f);
+    let code = code(~globals);
+    /* The parts of a block's bar: the step's keyword, the plain words of
+     * its sentence, and code the checker derived. */
+    let bar_keyword = text => div_c("step-arm-keyword", [Node.text(text)]);
+    let bar_word = text => div_c("step-arm-word", [Node.text(text)]);
+    let derived = any => div_c("step-arm-code", [code(any)]);
+    /* `: <type>` for a variable a step binds, as its body's first row
+     * sees it: the statics give a proof's binder no type of its own. */
+    let typed_var = (p: Pat.t, rows: list(Rows.t)) =>
+      switch (Pat.get_var(p), rows) {
+      | (Some(x), [first, ..._]) =>
+        Rows.ctx(first)
+        |> Option.bind(_, ~f=ctx =>
+             Ctx.lookup_var(SemanticCtx.get_ctx(ctx), x)
+           )
+        |> Option.map(~f=(entry: Ctx.var_entry) =>
+             [bar_word(":"), derived(Typ(entry.typ))]
+           )
+        |> Option.value(~default=[])
+      | _ => []
+      };
+    /* The steps written for `steps` at `row`: bridged to the step after a
+     * hole, with each focus's selector generalized. */
+    let final_steps = (row: Rows.t, steps: list(Proof.t)) =>
+      switch (Model.find(row.key, model)) {
+      | Some(local) =>
+        StepSearch.Bridge.steps(~proof, local.goal, row, steps)
+        |> StepSearch.generalized(local.goal)
+      | None => steps
+      };
+    /* Writes `steps` after `row`'s goal with `patch`, forcing the record
+     * open, or the rows just written would not be on screen. Focus goes
+     * to the box where the proof goes on, with the tab of the box written
+     * from, so that the next step is written the same way. */
+    let write_patch = (row: Rows.t, steps: list(Proof.t), patch) => {
+      let next = Focus.after_write(steps);
+      let carry =
+        switch (next) {
+        | Some(next) => [inject((row.key, Wrote(next)))]
+        | None => []
+        };
+      let focus =
+        switch (next) {
+        | Some(next) => [take_focus(Box(next))]
+        | None => []
+        };
+      Ui_effect.Many(
+        [globals.inject_global(Set(Evaluation(ForceShowRecord)))]
+        @ carry
+        @ [edit_syntax(patch)]
+        @ focus,
+      );
+    };
+    /* A form with an argument to fill in takes the caret into it instead of
+     * the box: the backing editor's caret moves into the new argument (a
+     * sub-editor takes no edits, and draws no caret, while the caret is
+     * outside it), the new step's sub-editor takes focus, and DOM focus
+     * follows after the render, as the click left it on the button. */
+    let write = (row: Rows.t, pick: Picker.pick) => {
+      let step = pick.step;
+      let steps = final_steps(row, [Picker.focused(pick)]);
+      let into = (patch, id, slot: Focus.slot) =>
+        Ui_effect.Many([
+          globals.inject_global(Set(Evaluation(ForceShowRecord))),
+          edit_syntax(patch),
+          backing.inject(Perform(Move(Goal(TileId(id))))),
+          take_focus(Splice(Proof.rep_id(step), slot)),
+          Ui_effect.of_sync_fun(
+            () => Haz3lcore.FocusEffect.schedule_cell(),
+            (),
+          ),
+        ]);
+      switch (
+        Picker.write_steps(row, steps),
+        pick.at,
+        Picker.Terms.arg_id(step.term),
+        step.term,
+      ) {
+      | (None, _, _, _) => Ui_effect.Ignore
+      | (Some(patch), None, Some(arg_id), _) => into(patch, arg_id, Arg)
+      | (Some(patch), None, None, _)
+      | (Some(patch), Some(_), _, _) => write_patch(row, steps, patch)
+      };
+    };
+    let write_steps = (row: Rows.t, steps: list(Proof.t)) => {
+      let steps = final_steps(row, steps);
+      switch (Picker.write_steps(row, steps)) {
+      | Some(patch) => write_patch(row, steps, patch)
+      | None => Ui_effect.Ignore
+      };
+    };
+    /* A slice of the proof text, edited in place in the backing editor.
+     * Read-only while the slice can't be found there (the statics lagging
+     * an edit). */
+    let splice = (~step: Proof.t, ~slot: Focus.slot, ~target, fallback: Any.t) => {
+      let focus = Focus.Splice(Proof.rep_id(step), slot);
+      div_c(
+        "inline-editor-wrapper",
+        [
+          switch (SubEditor.mk(backing.model.editor, ~target)) {
+          | Some(sub) =>
+            CodeEditable.View.view_sub(
+              ~globals,
+              ~channel=backing,
+              ~take_focus=take_focus(focus),
+              ~focused=focused(focus),
+              sub,
+            )
+          | None => div_c("proof-form-arg-static", [code(fallback)])
+          },
+        ],
+      );
+    };
+    /* The goal's editor. With `hints`, the steps it offers are
+     * highlighted, and a click on one takes it. */
+    /* With `into_box`, what is typed goes to the row's write box, which
+     * writes the selected part's replacement. */
+    let goal_editor =
+        (
+          ~hints: bool,
+          ~previewing: bool,
+          ~into_box,
+          row: Rows.t,
+          local: Model.local,
+        ) => {
+      let keys = (key: Key.t) =>
+        switch (key) {
+        /* With a selection, Escape clears it. */
+        | {key: D("Escape"), shift: Up, meta: Up, ctrl: Up, alt: Up, _}
+            when Picker.Goal.selected(local.goal) == None =>
+          Some(signal(ReturnToEditor))
+        | {key: D(text), meta: Up, ctrl: Up, alt: Up, _}
+            when into_box && String.length(text) == 1 =>
+          Some(
+            Ui_effect.Many([
+              take_focus(Box(row.key)),
+              inject((row.key, BoxEditor(Perform(Insert(text))))),
+              Ui_effect.of_sync_fun(
+                () => Haz3lcore.FocusEffect.schedule_cell(),
+                (),
+              ),
+            ]),
+          )
+        | _ => None
+        };
+      let goal = local.goal;
+      let write_opt = pick =>
+        pick
+        |> Option.map(~f=write(row))
+        |> Option.value(~default=Ui_effect.Ignore);
+      let inputs: Drawn.inputs = {
+        editor: {
+          editor: goal.editor,
+          deco: local.deco,
+          hints,
+          /* The selected part the box writes a replacement for is
+           * underlined as a focus's part is. */
+          replacing: into_box,
+          previewing,
+        },
+        focused: focused(Goal(row.key)),
+        settings: globals.settings,
+        font_metrics: globals.font_metrics,
+        meta_down: globals.meta_down,
+        color_highlights: globals.color_highlights,
+      };
+      Drawn.view(
+        row.key,
+        inputs,
+        {
+          signal:
+            fun
+            | MakeActive => take_focus(Goal(row.key))
+            | TakeStep(idx) => write_opt(Picker.take_step(goal, idx))
+            | Refl(idx) =>
+              write_opt(
+                Option.bind(
+                  ~f=Picker.Goal.refl_at(goal),
+                  List.nth(goal.refls, idx),
+                ),
+              ),
+          inject: a => inject((row.key, Goal(a))),
+          keys,
+        },
+        ({signal, inject, keys}) =>
+        StepperEditor.View.view(
+          ~globals,
+          ~signal,
+          ~inject,
+          ~selected=inputs.focused,
+          ~keys,
+          inputs.editor,
+        )
+      );
+    };
+    let goal_view =
+        (
+          ~hints,
+          ~previewing=false,
+          ~into_box=false,
+          ~prev_broken,
+          row: Rows.t,
+        ) =>
+      switch (Model.find(row.key, model)) {
+      | Some(local) =>
+        goal_editor(
+          ~hints=hints && prev_broken == None,
+          ~previewing,
+          ~into_box,
+          row,
+          local,
+        )
+      | None => div_c("step-placeholder", [])
+      };
+    let checking = (row: Rows.t) =>
+      switch (Model.find(row.key, model)) {
+      | Some(local) => local.checking
+      | None => false
+      };
+    let controls = (~top) =>
+      top && is_toplevel
+        ? [
+          Widgets.button(Icons.gear, _ =>
+            globals.inject_global(Set(Evaluation(ShowSettings)))
+          ),
+          Widgets.toggle(
+            ~tooltip="Show History",
+            "h",
+            globals.settings.core.evaluation.stepper_history,
+            _ =>
+            globals.inject_global(Set(Evaluation(ShowRecord)))
+          ),
+          Widgets.toggle(~tooltip="Show Stepper", "s", true, _ =>
+            signal(HideStepper)
+          ),
+        ]
+        : [];
+    let tabs = Model.tabs(~settings=globals.settings.core, ~cell=is_toplevel);
+    /* A chain's rows, then, until they reach it, the `true` a proof aims
+     * at: a quiet row shaped like a step row, so the chain reads evenly. A
+     * focus's chain rewrites part of a goal, so it aims at nothing. */
+    /* A step whose arms take its goal over (a form's body) steps to
+     * `true`: what is left to prove is in the arms. So the
+     * row after it is always `≡ true`, whether or not the arms are
+     * finished or the step is broken (its status is on its lozenge), and
+     * the chain aims at nothing more. */
+    let after_split = (above: option(Rows.t)) =>
+      switch (above) {
+      | Some(above) => Rows.hands_off_goal(above)
+      | None => false
+      };
+    let ends_in_split = (rows: list(Rows.t)) =>
+      switch (List.rev(rows)) {
+      | [{kind: End, _}, above, ..._] => after_split(Some(above))
+      | _ => false
+      };
+    let rec chain =
+            (~top=false, ~target=!is_toplevel, rows: list(Rows.t))
+            : list(Node.t) => [
+      Node.div(
+        ~attrs=[Attr.classes(["stepper", "cell-result"])],
+        rows_view(~top, ~prev_broken=None, rows)
+        @ (
+          target
+          && !refuted
+          && !ProofCheck.is_true(Rows.reached(rows))
+          && !ends_in_split(rows)
+            ? [Row.target(~globals)] : []
+        ),
+      ),
+    ]
+    and rows_view = (~top, ~prev_broken, rows: list(Rows.t)): list(Node.t) => {
+      let last =
+        ListUtil.last_opt(rows) |> Option.map(~f=(r: Rows.t) => r.key);
+      let (nodes, _, _) =
+        List.fold_left(
+          ~f=
+            ((nodes, prev_broken, above), row: Rows.t) => {
+              let status = Rows.Status.of_row(row);
+              let node =
+                view_row(
+                  ~top,
+                  ~after_split=row.kind == End && after_split(above),
+                  ~prev_broken,
+                  ~status,
+                  ~only=List.length(rows) == 1,
+                  ~is_last=last == Some(row.key),
+                  row,
+                );
+              (nodes @ node, Rows.Status.broken_mark(status), Some(row));
+            },
+          ~init=([], prev_broken, None),
+          rows,
+        );
+      nodes;
+    }
+    and view_row =
+        (
+          ~top,
+          /* An end row under a step whose arms take its goal over: `≡ true`
+           * and the stepper's controls. */
+          ~after_split=false,
+          ~prev_broken,
+          ~status,
+          ~only,
+          ~is_last,
+          row: Rows.t,
+        )
+        : list(Node.t) =>
+      switch (row.kind) {
+      /* With history off, only the rows where the proof continues show. */
+      | Step(_) when !globals.settings.core.evaluation.stepper_history => []
+      | Step(nested) =>
+        let step = row.step;
+        let conditions = Rows.side_conditions(row);
+        let expanded =
+          switch (Model.find(row.key, model)) {
+          | Some(local) => local.expanded
+          | None => []
+          };
+        let toggle = i => inject((row.key, ToggleCondition(i)));
+        let layout = Rows.layout(row, ~expanded);
+        let is_open = i =>
+          switch (layout) {
+          | Block({conditions, _}) =>
+            List.mem(conditions, i, ~equal=Int.equal)
+          | Line => false
+          };
+        let dots =
+          List.concat(
+            List.mapi(
+              ~f=
+                (i, ob) =>
+                  is_open(i) ? [] : [Condition.dot(~toggle=toggle(i), ob)],
+              conditions,
+            ),
+          );
+        let block =
+          switch (layout) {
+          | Line => None
+          | Block({conditions: open_conditions, arms: has_arms}) =>
+            Some(
+              List.filter_map(
+                ~f=
+                  i =>
+                    List.nth(conditions, i)
+                    |> Option.map(~f=ob =>
+                         Condition.view(~globals, ~toggle=toggle(i), ob)
+                       ),
+                open_conditions,
+              )
+              @ (has_arms ? arms(row, nested) : []),
+            )
+          };
+        Row.view(
+          ~globals,
+          ~status,
+          ~show_equiv=Model.find(row.key, model) != None,
+          ~after_broken=prev_broken != None,
+          ~checking=checking(row),
+          ~delete=Some(edit_syntax(Picker.Patches.remove(step))),
+          ~editor_view=goal_view(~hints=false, ~prev_broken, row),
+          ~justification=Node.text(justification(step)),
+          ~dots,
+          ~block,
+          (),
+        );
+      | Hole
+      | End =>
+        /* A `?` marks a hole written mid-proof, whose box writes between
+         * rows. At the end, the box alone says the proof continues here. */
+        let unknown =
+          row.kind == Hole && !is_last
+            ? [div_c("step-unknown", [Node.text("?")])] : [];
+        /* What Enter would write, previewed on the line above the box. */
+        let lozenge = (clss, text) => [
+          div_c("write-preview " ++ clss, [Node.text(text)]),
+        ];
+        let preview =
+          switch (Model.find(row.key, model)) {
+          | Some({checking: true, _}) => lozenge("checking", "checking…")
+          | Some({box: Some(box), _})
+              when row.continues && Box.current(~tabs, box) == Write =>
+            switch (Box.verdict(box)) {
+            | Some(Found([_, ..._] as steps)) =>
+              lozenge(
+                "",
+                String.concat(
+                  ~sep=" · ",
+                  List.map(~f=justification, steps),
+                ),
+              )
+            | Some(Searching) => lozenge("searching", "searching…")
+            /* The box's hint says nothing proves the step. */
+            | Some(NotFound)
+            | Some(Found([]))
+            | None => []
+            }
+          | _ => []
+          };
+        let justification =
+          div_c(
+            "missing-step-justification",
+            unknown
+            @ preview
+            @ [
+              Node.div(
+                ~attrs=[Attr.classes(["stepper-controls"])],
+                controls(~top),
+              ),
+            ],
+          );
+        /* Splices the written `?`, and its `;`, out of the proof. A hole
+         * that is the whole chain is left alone. */
+        let delete =
+          row.kind == Hole && !only
+            ? Some(edit_syntax(Picker.Patches.remove(row.step))) : None;
+        /* A finished chain, or one after a broken step, has nothing to
+         * write. */
+        let box =
+          switch (prev_broken, Model.find(row.key, model)) {
+          | (None, Some({box: Some(box), goal, _}))
+              when row.continues && !ProofCheck.is_true(row.goal) =>
+            Some((box, goal))
+          | _ => None
+          };
+        let hints =
+          switch (box) {
+          | Some((box, _)) =>
+            Box.current(~tabs, box) == Step && !checking(row)
+          | None => false
+          };
+        let unproven = Rows.is_unproven(~proof_map, row);
+        /* With part of the goal selected, the box writes its
+         * replacement. */
+        let replacing =
+          switch (box) {
+          | Some((box, goal)) when Box.current(~tabs, box) == Write =>
+            Update.selected_part(goal) == None ? None : Box.columns(goal)
+          | _ => None
+          };
+        /* Whether to mark where the highlighted use of a rule would act. */
+        let previewing =
+          switch (box) {
+          | Some((box, _)) => Box.current(~tabs, box) == Write
+          | None => false
+          };
+        let box =
+          switch (box) {
+          | Some((box, goal)) => [
+              Box.view(
+                ~globals,
+                ~key=row.key,
+                ~tabs,
+                ~inject=a => inject((row.key, a)),
+                ~write=write(row),
+                ~write_steps=write_steps(row),
+                ~take_focus=take_focus(Box(row.key)),
+                ~focused=focused(Box(row.key)),
+                ~escape=
+                  Ui_effect.Many([
+                    take_focus(Goal(row.key)),
+                    Ui_effect.of_sync_fun(
+                      () => Haz3lcore.FocusEffect.schedule_cell(),
+                      (),
+                    ),
+                  ]),
+                ~replacing,
+                box,
+                goal,
+              ),
+            ]
+          | None => []
+          };
+        switch (prev_broken, Model.find(row.key, model)) {
+        | _ when after_split => [Row.reached_true(~globals), justification]
+        | (Some(_), _)
+        | (None, Some(_)) =>
+          Row.view(
+            ~globals,
+            ~status,
+            ~show_equiv=true,
+            ~after_broken=prev_broken != None,
+            ~pending=unproven,
+            ~checking=checking(row),
+            ~delete,
+            ~editor_view=
+              goal_view(
+                ~hints,
+                ~previewing,
+                ~into_box=replacing != None,
+                ~prev_broken,
+                row,
+              ),
+            ~justification,
+            (),
+          )
+          @ box
+        | (None, None) => [justification]
+        };
+      }
+    /* The goals a step creates, as dark arms: a bar over a slot holding
+     * the arm's own stepper. The bar is a sentence opening with the step's
+     * keyword, as on its lozenge: every part of it written in the proof
+     * text is an editor onto that text, and every part the checker derives
+     * (a type, a default name, a case's facts) is printed code. */
+    and arms = (row: Rows.t, nested: Rows.nested): list(Node.t) => {
+      let step = row.step;
+      let arm = (bar, slot) => [
+        div_c("step-arm-bar", bar),
+        div_c("step-slot", slot),
+      ];
+      let dark = sections => [div_c("step-section arm", sections)];
+      /* The step's `i`-th child in the proof text, edited in place. */
+      let editor = (i, fallback) =>
+        splice(
+          ~step,
+          ~slot=Arg,
+          ~target=SubEditor.Target.child(~anchor=Proof.rep_id(step), i),
+          fallback,
+        );
+      switch (nested, step.term) {
+      | (Body(rows), Forall(p, _)) =>
+        dark(
+          arm(
+            [bar_keyword("forall"), editor(0, Pat(p))]
+            @ typed_var(p, rows),
+            chain(rows),
+          ),
+        )
+      /* Not an arm: the part the goal above underlines, rewritten in a box
+       * an arrow runs to from that part, as the write box's does. */
+      | (Focus(rows), Focus(_)) => focus_box(row, rows)
+      | (Leaf | Body(_) | Focus(_), _) => []
+      };
+    }
+    /* A focus's steps, in a box an arrow runs to from the part they
+     * rewrite. Its range is a selection in the goal, so the box has no
+     * bar to edit it in. */
+    and focus_box = (row: Rows.t, rows: list(Rows.t)): list(Node.t) => {
+      let part =
+        Model.find(row.key, model)
+        |> Option.bind(~f=(local: Model.local) =>
+             ListUtil.hd_opt(local.deco.acts_on)
+           );
+      let col = c => float_of_int(c) *. globals.font_metrics.col_width;
+      let (start, shift) =
+        switch (part) {
+        | Some({origin, last}) =>
+          let last = last.row == origin.row ? last.col : origin.col + 1;
+          ((col(origin.col) +. col(last)) /. 2., col(last) +. 10.);
+        | None => (col(1), col(3))
+        };
+      [
+        div_c(
+          "step-focus",
+          [
+            curved_arrow(~start, ~end_=shift),
+            Node.div(
+              ~attrs=[
+                Attr.classes(["step-focus-box"]),
+                Attr.create(
+                  "style",
+                  sprintf("--shift: %.1fpx", shift +. 4.),
+                ),
+              ],
+              chain(~target=false, rows),
+            ),
+          ],
+        ),
+      ];
+    };
+    let settings_modal =
+      is_toplevel && globals.settings.core.evaluation.show_settings
+        ? SettingsModal.view(
+            ~inject=u => globals.inject_global(Set(u)),
+            globals.settings.core.evaluation,
+          )
+        : [];
+    let rows =
+      is_toplevel
+        ? Rows.chain(~proof_map, proof) : Rows.of_theorem(~proof_map, proof);
+    settings_modal @ chain(~top=true, rows);
+  };
+};
```

</details>

<details open>
<summary><code>src/language/term/Proof.re</code> · `args_have_hole`: a hole in a step's own arguments.</summary>

<!-- changetour:hunk file="src/language/term/Proof.re" summary="`args_have_hole`: a hole in a step's own arguments." baseBlob="eade5fc29c485eedcdb4be83d70c3017ca06c95d" -->

```diff
@@ -87,3 +87,62 @@ let rec has_hole = (p: t): bool =>
   | Focus(_)
   | Forall(_) => List.exists(~f=has_hole, children(p))
   };
+
+/* Do the step's own arguments contain a hole? Unlike `has_hole`, this
+ * skips nested sub-proofs: the stepper shows a hole in a case body as its
+ * own "…" row, but a hole in an argument (a forall binder, a focus's
+ * selector) has no other indicator. */
+let rec args_have_hole = (p: t): bool => {
+  module M = {
+    exception Found_hole;
+  };
+  let is_exp_hole = (e: Exp.t) =>
+    switch (Exp.term_of(e)) {
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_) => true
+    | _ => false
+    };
+  let is_pat_hole = (p: Pat.t) =>
+    switch (Pat.term_of(p)) {
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_) => true
+    | _ => false
+    };
+  let raise_on_hole = (is_hole, cont, tm) =>
+    is_hole(tm) ? raise(M.Found_hole) : cont(tm);
+  let exp = (e: Exp.t): bool =>
+    switch (
+      Exp.map_term(
+        ~f_exp=raise_on_hole(is_exp_hole),
+        ~f_pat=raise_on_hole(is_pat_hole),
+        e,
+      )
+    ) {
+    | _ => false
+    | exception M.Found_hole => true
+    };
+  let pat = (p: Pat.t): bool =>
+    switch (Pat.map_term(~f_pat=raise_on_hole(is_pat_hole), p)) {
+    | _ => false
+    | exception M.Found_hole => true
+    };
+  let inst = (inst: option((Exp.t, Exp.t))): bool =>
+    switch (inst) {
+    | None => false
+    | Some((v, i)) => exp(v) || exp(i)
+    };
+  switch (p.term) {
+  | EmptyHole
+  | Invalid(_)
+  | MultiHole(_)
+  | Seq(_, _) => false
+  | Parens(p) => args_have_hole(p)
+  | AxiomStep({equality, instantiation, direction: _}) =>
+    exp(equality) || inst(instantiation)
+  | EvalStep => false
+  | Focus({selector, _}) => exp(selector)
+  | Forall(x, _) => pat(x)
+  };
+};
```

</details>

`Theorems` gives each theorem its stepper. Proof syntax is read from the current statics, so a step just written gets its row at once. Goals come from the last completed check. A view of each theorem is cached by its inputs, so typing in one theorem's write box does not redraw the others. A goal editor's highlights are read off its layout only when the editor or its marks change, which is what `Arms.geometry` is split out for.

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code> · Theorem steppers always show the proof's history.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" summary="Theorem steppers always show the proof's history." baseBlob="511d1f13ae9d7b8f522284f61cf8e2c4e047d79c" -->

```diff
@@ -2,17 +2,34 @@ open Util;
 open Language;
 open Poly;
 
-/* The theorems of a cell, each with its proof's status. The theorems and
- * their proof map come from the last completed evaluation. */
+/* The theorems of a cell, each with its stepper. The
+ * theorems and their proof map come from the last completed evaluation,
+ * checked with the statics of its request. Their proofs' syntax is read
+ * from the current statics, so a step just written has its row (and its
+ * sub-editors, which take focus) at once; it shows a goal once a check
+ * reaches it. */
 
 /* This file follows conventions in [docs/ui-architecture.md] */
 
+/* Theorem steppers always show the proof's history. */
+let with_proof_settings = (settings: CoreSettings.t): CoreSettings.t => {
+  ...settings,
+  evaluation: {
+    ...settings.evaluation,
+    enable_proof: true,
+    stepper_history: true,
+  },
+};
+
 module Model = {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type theorem = {
     name: string,
     /* The proof as written; a hole when there is none. */
     proof: Proof.t,
+    /* The program its proof was checked in. */
+    program: StepperPicker.Program.t,
+    stepper: StepperView.Model.t,
   };
 
   [@deriving (show({with_path: false}), sexp, yojson)]
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" baseBlob="511d1f13ae9d7b8f522284f61cf8e2c4e047d79c" -->

```diff
@@ -22,12 +39,15 @@ module Model = {
     thm_map: Id.Map.t(theorem),
     /* The cell's ProofMap, shared by all its theorems. */
     proof_map: ProofMap.t,
+    /* The statics of the proofs' syntax. */
+    info_map: Statics.Map.t,
   };
 
   let init = {
     thms: [],
     thm_map: Id.Map.empty,
     proof_map: ProofMap.empty,
+    info_map: Statics.Map.empty,
   };
 
   let theorems = (model: t): list((Id.t, theorem)) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/Theorems.re</code> · Each theorem's stepper, with views cached by their inputs.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/Theorems.re" summary="Each theorem's stepper, with views cached by their inputs." baseBlob="511d1f13ae9d7b8f522284f61cf8e2c4e047d79c" -->

```diff
@@ -55,82 +75,358 @@ module Model = {
   };
 };
 
+/* The theorems drawn last, by id. A theorem whose inputs are all the same
+ * objects as when it was drawn gets the same node, which the virtual DOM
+ * then skips: a key in one theorem's write box changes no other. Kept
+ * outside the model, as only the view uses it. A kept node's handlers
+ * close over these inputs and the cell's dispatchers alone, so they act
+ * on the theorem as it is. */
+module Drawn = {
+  type inputs = {
+    theorem: Model.theorem,
+    proof_map: ProofMap.t,
+    info_map: Statics.Map.t,
+    selected: option(StepperView.Focus.t),
+    main_editor: CodeEditable.Model.t,
+    settings: Settings.t,
+    font_metrics: FontMetrics.t,
+    meta_down: bool,
+    color_highlights: option(ColorSteps.colorMap),
+  };
+
+  let entries: Hashtbl.t(Id.t, (inputs, Virtual_dom.Vdom.Node.t)) =
+    Hashtbl.create(16);
+
+  let same = (a: inputs, b: inputs) =>
+    phys_equal(a.theorem, b.theorem)
+    && phys_equal(a.proof_map, b.proof_map)
+    && phys_equal(a.info_map, b.info_map)
+    && a.selected == b.selected
+    /* The cell builds its editor's records again on every pass, its zipper
+     * included, around the same syntax and statics. A sub-editor reads the
+     * zipper only for its caret, so a theorem whose sub-editor has focus
+     * is always drawn. */
+    && (
+      switch (b.selected) {
+      | Some(Splice(_)) => false
+      | Some(Goal(_) | Box(_))
+      | None => true
+      }
+    )
+    && phys_equal(a.main_editor.editor.syntax, b.main_editor.editor.syntax)
+    && phys_equal(
+         a.main_editor.statics.info_map,
+         b.main_editor.statics.info_map,
+       )
+    && phys_equal(
+         a.main_editor.statics.error_ids,
+         b.main_editor.statics.error_ids,
+       )
+    && phys_equal(
+         a.main_editor.statics.warning_ids,
+         b.main_editor.statics.warning_ids,
+       )
+    && phys_equal(
+         a.main_editor.statics.completion,
+         b.main_editor.statics.completion,
+       )
+    && phys_equal(a.main_editor.dynamics, b.main_editor.dynamics)
+    && a.main_editor.context_menu == b.main_editor.context_menu
+    && phys_equal(a.settings, b.settings)
+    && phys_equal(a.font_metrics, b.font_metrics)
+    && a.meta_down == b.meta_down
+    && phys_equal(a.color_highlights, b.color_highlights);
+
+  let view = (id: Id.t, inputs: inputs, draw: unit => Virtual_dom.Vdom.Node.t) =>
+    switch (Hashtbl.find_opt(entries, id)) {
+    | Some((last, node)) when same(last, inputs) => node
+    | Some(_)
+    | None =>
+      let node = draw();
+      Hashtbl.replace(entries, id, (inputs, node));
+      node;
+    };
+};
+
 module Update = {
+  open Updated;
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t =
+    | TheoremUpdate(Id.t, StepperView.Update.t);
+
+  let update =
+      (~settings: Settings.t, action, model: Model.t): Updated.t(Model.t) => {
+    let settings = {
+      ...settings,
+      core: with_proof_settings(settings.core),
+    };
+    switch (action) {
+    | TheoremUpdate(id, action) =>
+      switch (Id.Map.find_opt(id, model.thm_map)) {
+      | Some(thm) =>
+        let* stepper =
+          StepperView.Update.update(~settings, action, thm.stepper);
+        {
+          ...model,
+          thm_map:
+            Id.Map.add(
+              id,
+              {
+                ...thm,
+                stepper,
+              },
+              model.thm_map,
+            ),
+        };
+      | None => model |> raise_invalid_action
+      }
+    };
+  };
+
   let calculate =
-      /* The cell's current statics. */
       (
+        ~settings: Calc.t(CoreSettings.t),
+        /* The cell's current statics. */
         ~statics: Calc.t(Haz3lcore.CachedStatics.t),
-        ~dynamics: Calc.t(option(Dynamics.t)),
+        /* A completed evaluation and the statics of its request
+         * (EvalResult.Model.checked). */
+        ~checked: Calc.t(option((Haz3lcore.CachedStatics.t, Dynamics.t))),
+        /* Whether a newer evaluation is running, whose check will give the
+         * goals of steps written since `checked`. */
+        ~checking: bool,
         model: Model.t,
       )
       : Model.t =>
-    switch (statics, dynamics) {
-    | (OldValue(_), OldValue(_)) => model
+    switch (settings, statics, checked) {
+    | (OldValue(_), OldValue(_), OldValue(_)) => model
     | _ =>
-      switch (Calc.get_value(dynamics)) {
-      | None => Model.init
-      | Some(dynamics) =>
-        let info_map = Calc.get_value(statics).info_map;
-        let theorem = ((id, name, _, _)) => {
-          let proof =
-            switch (
-              Statics.Map.lookup_exp(id, info_map)
-              |> Option.map(~f=(info: Info.exp) =>
-                   Exp.term_of(info.user_term)
-                 )
-            ) {
-            | Some(Theorem(_, _, proof, _)) => proof
-            | _ => Proof.fresh(EmptyHole)
-            };
-          (
-            id,
-            Model.{
-              name,
-              proof,
+      let settings = with_proof_settings(Calc.get_value(settings));
+      /* `after`, once the drawn nodes of the theorems it drops are
+       * forgotten. */
+      let prune = (after: Model.t): Model.t => {
+        Id.Map.iter(
+          (id, thm: Model.theorem) =>
+            if (!Id.Map.mem(id, after.thm_map)) {
+              Hashtbl.remove(Drawn.entries, id);
+              StepperView.Drawn.prune(
+                ~before=thm.stepper,
+                ~after=StepperView.Model.init,
+              );
             },
-          );
-        };
+          model.thm_map,
+        );
+        after;
+      };
+      switch (Calc.get_value(checked)) {
+      | None => prune(Model.init)
+      | Some((checked_statics, dynamics)) =>
+        let proof_map =
+          Calc.is_new(checked) ? dynamics.proof_map : model.proof_map;
+        /* The same object for as long as the check is the same, so a
+         * stepper can tell its goals' offers still hold without comparing
+         * them. */
+        let program = (id): StepperPicker.Program.t =>
+          switch (Id.Map.find_opt(id, model.thm_map)) {
+          | Some({program, _})
+              when phys_equal(program.info_map, checked_statics.info_map) => program
+          | Some(_)
+          | None => {
+              info_map: checked_statics.info_map,
+              typing:
+                Statics.Map.lookup_exp(id, checked_statics.info_map)
+                |> Option.map(~f=(info: Info.exp) => info.ctx)
+                |> Option.value(~default=Ctx.empty),
+            }
+          };
+        let info_map = Calc.get_value(statics).info_map;
+        let syntax = id =>
+          switch (Statics.Map.lookup_exp(id, info_map)) {
+          | Some(info) => Some(info)
+          | None => Statics.Map.lookup_exp(id, checked_statics.info_map)
+          };
+        /* Each theorem keeps its stepper's state from the last pass. */
+        let theorem = ((id, name, _, _)) =>
+          switch (
+            syntax(id)
+            |> Option.map(~f=(info: Info.exp) => Exp.term_of(info.user_term)),
+            Id.Map.find_opt(id, model.thm_map),
+          ) {
+          | (Some(Theorem(_, _, proof, _)), last) =>
+            let stepper =
+              switch (last) {
+              | Some(thm) => thm.stepper
+              | None => StepperView.Model.init
+              };
+            let program = program(id);
+            let stepper =
+              StepperView.Update.calculate(
+                ~settings,
+                ~program,
+                ~checking,
+                StepperRows.of_theorem(~proof_map, proof),
+                stepper,
+              );
+            (
+              id,
+              Model.{
+                name,
+                proof,
+                program,
+                stepper,
+              },
+            );
+          | (_, _) => (
+              id,
+              Model.{
+                name,
+                proof: Proof.fresh(EmptyHole),
+                program: program(id),
+                stepper: StepperView.Model.init,
+              },
+            )
+          };
         let theorems = List.rev_map(~f=theorem, dynamics.theorems);
-        {
+        prune({
           thms: List.map(~f=fst, theorems),
           thm_map: Id.Map.of_list(theorems),
-          proof_map: dynamics.proof_map,
-        };
-      }
+          proof_map,
+          info_map,
+        });
+      };
+    };
+};
+
+module Focus = {
+  open Cursor;
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = (Id.t, StepperView.Focus.t);
+
+  let get_cursor_info = (~inject, ~focus as (id, focus): t, model: Model.t) =>
+    switch (Id.Map.find_opt(id, model.thm_map)) {
+    | Some(thm) =>
+      let+ c =
+        StepperView.Focus.get_cursor_info(
+          ~inject=x => inject(Update.TheoremUpdate(id, x)),
+          ~focus,
+          thm.stepper,
+        );
+      Update.TheoremUpdate(id, c);
+    | None => Cursor.empty
     };
 };
 
 module View = {
   open WebUtil;
 
-  let view = (model: Model.t) => {
-    let theorem = ((id, {name, proof}: Model.theorem)) => {
-      let status = Obligations.Status.of_proof(model.proof_map, proof);
+  /* The steppers' settings, the same object while they are the same, so
+   * that a stepper's rows can tell that nothing they show changed. The
+   * cell builds its settings again on every render, so they are compared
+   * by value. */
+  let last_settings: ref(option(Settings.t)) = ref(None);
+  let stepper_settings = (settings: Settings.t): Settings.t => {
+    let steppers = {
+      ...settings,
+      core: with_proof_settings(settings.core),
+    };
+    switch (last_settings^) {
+    | Some(last) when last == steppers => last
+    | Some(_)
+    | None =>
+      last_settings := Some(steppers);
+      steppers;
+    };
+  };
+
+  let view =
+      (
+        ~globals: Globals.t,
+        ~take_focus: Focus.t => Ui_effect.t(unit),
+        ~return_to_editor: Ui_effect.t(unit),
+        ~inject: Update.t => Ui_effect.t(unit),
+        ~selected: option(Focus.t),
+        /* Writes a patch into the cell's program. */
+        ~edit_syntax: Haz3lcore.EditorTransform.patch => Ui_effect.t(unit),
+        /* The cell's editor, which the steppers' sub-editors splice into. */
+        ~main_editor: CodeEditable.Channel.t,
+        model: Model.t,
+      ) => {
+    let globals = {
+      ...globals,
+      settings: stepper_settings(globals.settings),
+    };
+    let theorem = ((id, {name, proof, program: _, stepper}: Model.theorem)) => {
+      let proof_map = model.proof_map;
+      let status = Obligations.Status.of_proof(proof_map, proof);
+      let dom_id = "theorem-" ++ Id.to_string(id);
+      let header =
+        div_c(
+          "theorem-header",
+          [
+            Node.strong([Node.text("Proof of theorem ")]),
+            Node.text(name),
+            Node.div(
+              ~attrs=[
+                Attr.classes([
+                  "theorem-status",
+                  Obligations.Status.class_(status),
+                ]),
+              ],
+              [Node.text(Obligations.Status.label(status))],
+            ),
+          ],
+        );
+      let stepper =
+        StepperView.View.view(
+          ~globals,
+          ~signal=
+            fun
+            | MakeActive(f) => take_focus((id, f))
+            | HideStepper => Ui_effect.Ignore
+            | ReturnToEditor => return_to_editor,
+          ~inject=a => inject(Update.TheoremUpdate(id, a)),
+          ~selected=
+            switch (selected) {
+            | Some((id', f)) when id == id' => Some(f)
+            | _ => None
+            },
+          ~is_toplevel=false,
+          ~edit_syntax,
+          ~backing=main_editor,
+          ~proof_map,
+          proof,
+          stepper,
+        );
       Node.div(
-        ~attrs=[
-          Attr.id("theorem-" ++ Id.to_string(id)),
-          Attr.classes(["theorem"]),
-        ],
-        [
-          div_c(
-            "theorem-header",
-            [
-              Node.strong([Node.text("Proof of theorem ")]),
-              Node.text(name),
-              Node.div(
-                ~attrs=[
-                  Attr.classes([
-                    "theorem-status",
-                    Obligations.Status.class_(status),
-                  ]),
-                ],
-                [Node.text(Obligations.Status.label(status))],
-              ),
-            ],
-          ),
-        ],
+        ~attrs=[Attr.id(dom_id), Attr.classes(["theorem"])],
+        [header] @ stepper,
       );
     };
-    List.map(~f=theorem, Model.theorems(model));
+    List.map(
+      ~f=
+        ((id, thm: Model.theorem)) =>
+          Drawn.view(
+            id,
+            {
+              theorem: thm,
+              proof_map: model.proof_map,
+              info_map: model.info_map,
+              selected:
+                switch (selected) {
+                | Some((id', f)) when id == id' => Some(f)
+                | _ => None
+                },
+              main_editor: main_editor.model,
+              settings: globals.settings,
+              font_metrics: globals.font_metrics,
+              meta_down: globals.meta_down,
+              color_highlights: globals.color_highlights,
+            },
+            () =>
+            theorem((id, thm))
+          ),
+      Model.theorems(model),
+    );
   };
 };
```

</details>

<details open>
<summary><code>src/web/app/editors/result/StepperEditor.re</code> · StepperEditor.re: a goal editor's highlights, read off its layout.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/StepperEditor.re" summary="StepperEditor.re: a goal editor's highlights, read off its layout." baseBlob="11a59d46c0128ff5c8d88a5a0e0e953e09f5dc65" -->

```diff
@@ -0,0 +1,223 @@
+open Util;
+open Haz3lcore;
+open Poly;
+
+/* This file follows conventions in [docs/ui-architecture.md] */
+
+/* Where a goal editor's highlights and lines go. They are read off the
+ * editor's layout when the editor or what it marks changes, not on every
+ * render. */
+module Deco = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type marks = {
+    /* The offered steps and reflexivities, which a click takes. */
+    next_steps: list(Id.t),
+    refls: list(Id.t),
+    /* The part the step below acts on. */
+    acts_on: option(Id.t),
+    /* The selected part, which the write box writes a replacement for. */
+    selected: option(Id.t),
+    /* The part a step the user is choosing would act on. */
+    previewing: option(Id.t),
+  };
+
+  let no_marks = {
+    next_steps: [],
+    refls: [],
+    acts_on: None,
+    selected: None,
+    previewing: None,
+  };
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    marks,
+    /* The layout read. */
+    [@opaque]
+    syntax: CachedSyntax.t,
+    /* In the order of their marks, so that a click on one takes it by
+     * index. None for a mark the editor doesn't draw. */
+    next_steps: list(option(Arms.geometry)),
+    refls: list(option(Arms.geometry)),
+    /* A line under each row the part covers. */
+    acts_on: list(Measured.measurement),
+    selected: list(Measured.measurement),
+    previewing: list(Measured.measurement),
+  };
+
+  let mk = (~syntax: CachedSyntax.t, marks: marks): t => {
+    let measured = CachedSyntax.measured(syntax);
+    let arm = id =>
+      Option.bind(TermData.root_tile(id, syntax.term_data), ~f=tile =>
+        Arms.geometry(
+          ~term_data=syntax.term_data,
+          ~terms=syntax.terms,
+          ~measured,
+          tile,
+        )
+      );
+    let line = id =>
+      switch (
+        Option.bind(id, ~f=id =>
+          TermData.extreme_measures(id, syntax.term_data, measured)
+        )
+      ) {
+      | None => []
+      | Some((origin, last)) =>
+        ListUtil.range(~lo=origin.row, last.row + 1)
+        |> List.map(~f=row => {
+             let shape = Measured.Rows.find(row, measured.rows);
+             Measured.{
+               origin: {
+                 row,
+                 col: row == origin.row ? origin.col : shape.content_start,
+               },
+               last: {
+                 row,
+                 col: row == last.row ? last.col : shape.content_end,
+               },
+             };
+           })
+      };
+    {
+      marks,
+      syntax,
+      next_steps: List.map(~f=arm, marks.next_steps),
+      refls: List.map(~f=arm, marks.refls),
+      acts_on: line(marks.acts_on),
+      selected: line(marks.selected),
+      previewing: line(marks.previewing),
+    };
+  };
+
+  /* `deco` itself while its editor's syntax and its marks are the same,
+   * so that its identity says whether it changed. */
+  let update = (~syntax: CachedSyntax.t, marks: marks, deco: t): t =>
+    phys_equal(syntax, deco.syntax) && marks == deco.marks
+      ? deco : mk(~syntax, marks);
+};
+
+module Model = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    editor: CodeSelectable.Model.t,
+    deco: Deco.t,
+    /* Whether the offered steps and reflexivities are highlighted. */
+    hints: bool,
+    /* Whether the line goes under the selected part instead of where the
+     * step acts. */
+    replacing: bool,
+    previewing: bool,
+  };
+};
+
+module Update = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = CodeSelectable.Update.t;
+};
+
+module Selection = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = CodeSelectable.Selection.t;
+
+  let get_cursor_info = CodeSelectable.Selection.get_cursor_info;
+};
+
+module View = {
+  type event =
+    | MakeActive
+    | TakeStep(int)
+    | Refl(int);
+
+  /* Highlights on the offered steps and reflexivities, where a click
+   * takes one, and lines under parts, which take no click: they mark
+   * where a step acts, which isn't a step to take. */
+  let deco =
+      (
+        ~font_metrics: FontMetrics.t,
+        signal: event => Ui_effect.t(unit),
+        model: Model.t,
+      ) => {
+    let deco = model.deco;
+    let rows = CachedSyntax.measured(deco.syntax).rows;
+    let highlights = (~cls, arms, take: int => event) =>
+      arms
+      |> List.mapi(~f=(i, arm) =>
+           Option.map(
+             ~f=
+               arm =>
+                 WebUtil.div_c(
+                   cls,
+                   Arms.of_geometry(
+                     ~attr=[
+                       WebUtil.Attr.on_mousedown(_ => signal(take(i))),
+                     ],
+                     ~font_metrics,
+                     ~rows,
+                     arm,
+                   ),
+                 ),
+             arm,
+           )
+         )
+      |> List.filter_map(~f=Fn.id);
+    let lines = (~cls, lines) =>
+      List.map(
+        ~f=
+          (line: Measured.measurement) =>
+            Virtual_dom.Vdom.Node.div(
+              ~attrs=[
+                WebUtil.Attr.classes([cls]),
+                DecUtil.abs_style(~font_metrics, line),
+              ],
+              [],
+            ),
+        lines,
+      );
+    (
+      model.hints
+        ? highlights(~cls="step-next", deco.next_steps, i => TakeStep(i))
+          @ highlights(~cls="step-refl", deco.refls, i => Refl(i))
+        : []
+    )
+    @ lines(
+        ~cls="step-acts-on",
+        model.replacing ? deco.selected : deco.acts_on,
+      )
+    @ (model.previewing ? lines(~cls="step-previewing", deco.previewing) : []);
+  };
+
+  /* Steppers don't support probe dynamics - expressions shown are
+     intermediate evaluation steps, not the main program being probed. */
+  let view =
+      (
+        ~globals: Globals.t,
+        ~inject,
+        ~signal: event => 'a,
+        ~overlays=[],
+        ~keys: Util.Key.t => option(Ui_effect.t(unit))=_ => None,
+        ~selected,
+        ~_dynamics: Language.Dynamics.Map.t=Language.Dynamics.Map.empty,
+        model: Model.t,
+      ) => {
+    CodeSelectable.View.view(
+      ~expand_selection=true,
+      ~keys,
+      ~dynamics=Language.Dynamics.Map.empty,
+      ~signal=
+        fun
+        | MakeActive => signal(MakeActive),
+      ~edit_mode=
+        EditMode.Editable({
+          inject,
+          escape: _ => Ui_effect.Ignore,
+          take_focus: _ => Ui_effect.Ignore,
+          focus: selected ? Some() : None,
+        }),
+      ~globals,
+      ~overlays=
+        overlays @ deco(~font_metrics=globals.font_metrics, signal, model),
+      model.editor,
+    );
+  };
+};
```

</details>

<details open>
<summary><code>src/web/app/editors/decoration/Arms.re</code> · `Arms.geometry` splits measuring a term's indication from drawing it.</summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" summary="`Arms.geometry` splits measuring a term's indication from drawing it." baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -308,18 +308,25 @@ let tiles_data =
   Id.Map.find(id, terms) |> Language.Any.ids |> List.filter_map(~f=of_tile);
 };
 
-let term =
+/* Where a term's indication goes, read off the layout, so that a caller
+ * can keep it and draw it again with `of_geometry`. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type geometry = {
+  tiles: list((Id.t, Mold.t, Shards.t)),
+  /* The term's extent, or None for a module's `;`, which is drawn as its
+   * shards alone. */
+  range: option((Point.t, Point.t)),
+};
+
+let geometry =
     (
-      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
       ~term_data: TermData.t,
       ~terms: TermMap.t,
       ~measured: Measured.t,
-      ~font_metrics: FontMetrics.t,
-      ~attr: option(list(Attr.t))=?,
       ~clip_right: option(Point.t)=None,
       tile: Tile.t,
     )
-    : list(Node.t) => {
+    : option(geometry) => {
   let id = Language.Any.rep_id(Id.Map.find(tile.id, terms));
   let any_term = Id.Map.find(id, terms);
 
```

</details>

<details open>
<summary><code>src/web/app/editors/decoration/Arms.re</code> · The geometry is returned rather than drawn.</summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" summary="The geometry is returned rather than drawn." baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -342,34 +349,67 @@ let term =
     let msg = "Arms.term";
     switch (TermData.root_tile(tile.id, term_data)) {
     | Some(t) =>
-      shards(
-        ~refine_sort,
-        ~attr?,
-        ~font_metrics,
-        ~base_clss=None,
-        [(tile.id, Tile.mold(t), Measured.find_shards(~msg, t, measured))],
-      )
-    | None => []
+      Some({
+        tiles: [
+          (tile.id, Tile.mold(t), Measured.find_shards(~msg, t, measured)),
+        ],
+        range: None,
+      })
+    | None => None
     };
   } else {
     switch (TermData.extreme_measures(id, term_data, measured)) {
     | Some((l, r)) =>
-      let r = apply_clip(clip_right, r);
       let tiles = tiles_data(~term_data, ~terms, ~measured, tile);
-      let tiles = is_module ? List.filter(~f=is_not_semi_tile, tiles) : tiles;
-      term(
-        ~refine_sort,
-        ~font_metrics,
-        ~rows=measured.rows,
-        ~tiles,
-        (l, r),
-        ~attr?,
-      );
-    | _ => []
+      Some({
+        tiles: is_module ? List.filter(~f=is_not_semi_tile, tiles) : tiles,
+        range: Some((l, apply_clip(clip_right, r))),
+      });
+    | None => None
     };
   };
 };
 
+let of_geometry =
+    (
+      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
+      ~attr: option(list(Attr.t))=?,
+      ~font_metrics: FontMetrics.t,
+      ~rows: Rows.t,
+      {tiles, range}: geometry,
+    )
+    : list(Node.t) =>
+  switch (range) {
+  | Some(range) =>
+    term(~refine_sort, ~font_metrics, ~rows, ~tiles, range, ~attr?)
+  | None =>
+    shards(~refine_sort, ~attr?, ~font_metrics, ~base_clss=None, tiles)
+  };
+
+let term =
+    (
+      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
+      ~term_data: TermData.t,
+      ~terms: TermMap.t,
+      ~measured: Measured.t,
+      ~font_metrics: FontMetrics.t,
+      ~attr: option(list(Attr.t))=?,
+      ~clip_right: option(Point.t)=None,
+      tile: Tile.t,
+    )
+    : list(Node.t) =>
+  switch (geometry(~term_data, ~terms, ~measured, ~clip_right, tile)) {
+  | Some(geometry) =>
+    of_geometry(
+      ~refine_sort,
+      ~attr?,
+      ~font_metrics,
+      ~rows=measured.rows,
+      geometry,
+    )
+  | None => []
+  };
+
 let term =
     (
       ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
```

</details>

<details open>
<summary><code>src/web/app/editors/decoration/CaretDec.re</code> · A sub-editor passes its own caret position.</summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/CaretDec.re" summary="A sub-editor passes its own caret position." baseBlob="8a14144224066ea10be5f94ba2712842376796ac" -->

```diff
@@ -59,16 +59,27 @@ let view =
     (
       ~measured: Haz3lcore.Measured.t,
       ~font_metrics: FontMetrics.t,
+      /* Optional pre-computed caret position. Sub-editors pass this:
+       * their splice-local measured map can't measure the caret's
+       * representative piece at the splice boundary (it's the
+       * whitespace just outside), so they compute the point themselves
+       * (SubEditor.caret_point). */
+      ~origin: option(Point.t)=?,
       z: Haz3lcore.Zipper.t,
     )
     : Node.t => {
   open Haz3lcore;
   let side = side_of(z);
+  let origin =
+    switch (origin) {
+    | Some(origin) => origin
+    | None => Zipper.Caret.point(measured, z)
+    };
   main(
     ~font_metrics,
     ~profile={
       side,
-      origin: Zipper.Caret.point(measured, z),
+      origin,
       shape: Zipper.Caret.direction(z),
     },
   );
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/ProofMarkView.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/ProofMarkView.re" baseBlob="1ca4f11d11286405f0b7193841c9fe45a941f121" -->

```diff
@@ -4,8 +4,9 @@ open Util.WebUtil;
 open Util;
 open Language;
 
-/* Proof-check marks (ProofMark.t) as messages, for the cursor
-   inspector. */
+/* Proof-check marks (ProofMark.t) as messages, shared by the cursor
+   inspector, the stepper and the obligations panel so a failure reads the
+   same everywhere. */
 
 /* How the prover's read-only views show expressions: inline, with the
  * user's display settings. A read-only view draws no projectors, so a
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="db625b92bdc23fb0c8670b38771a0d196707d6b6" -->

```diff
@@ -21,7 +21,7 @@ let empty_hole: Simple.t = {
   group_id: ProofEmptyHole,
   form_id: ProofEmptyHole,
   abstract: ([proof("?")], []),
-  explanation: "An unfinished proof: the goal it is handed stays open, so the theorem reads incomplete.",
+  explanation: "An unfinished proof: the goal it is handed stays open, so the theorem reads incomplete. In the stepper, the write box here offers the steps that apply to this goal.",
   examples: [],
 };
 
```

</details>

<details open>
<summary><code>src/web/app/explainthis/data/ProofDoc.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/data/ProofDoc.re" baseBlob="db625b92bdc23fb0c8670b38771a0d196707d6b6" -->

```diff
@@ -37,7 +37,7 @@ let invalid: Simple.t = {
   group_id: ProofInvalid,
   form_id: ProofInvalid,
   abstract: ([proof("?")], []),
-  explanation: "Not a proof step: this text isn't any of the step forms, so nothing is checked here and the goal stays open.",
+  explanation: "Not a proof step: this text isn't any of the step forms, so nothing is checked here and the goal stays open. In the stepper, the write box here offers the steps that apply to this goal.",
   examples: [],
 };
 
```

</details>

<details open>
<summary><code>test/evaluator/Test_Obligations.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Obligations.re" baseBlob="bbc66e08aaf39e0faebb7758ad69b34c1e49c459" -->

```diff
@@ -78,6 +78,17 @@ let test_status = () => {
     "incomplete",
     status({|theorem t = 1 + 1 == 2 proof ? in t|}),
   );
+  let score = src =>
+    Web.Theorems.Model.get_score(
+      Test_StepperView.Fixture.mk(src).cell.theorems,
+    );
+  let score_t = Alcotest.(option(pair(float(0.), float(0.))));
+  Alcotest.check(
+    score_t,
+    "an open condition scores 0",
+    Some((0., 1.)),
+    score(repro),
+  );
 };
 
 /* End to end: the repro theorem's goal reaches `true` but one obligation
```

</details>

Proofs used to be checked with whatever statics were current, alongside the last dynamics. That needed a hack to keep the two in step. Now `EvalResult` keeps the statics each request was built from, and pairs them with that request's result in `checked`. A proof is therefore never checked against one program's statics and another program's environment.

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -35,6 +139,13 @@ module Model = {
      * changes. Worker replies carry the generation of their request, and
      * replies to an older request are refused. */
     request_gen: int,
+    /* The statics the latest request was built from. */
+    request_statics: option(Haz3lcore.CachedStatics.t),
+    /* The latest completed evaluation and the statics of its request,
+     * which Theorems checks proofs with. While a newer request is pending,
+     * or after it fails, the pair stays, so a proof is never checked
+     * against one program's statics and another's environment. */
+    checked: Calc.saved(option((Haz3lcore.CachedStatics.t, Dynamics.t))),
   };
 
   let init = {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -51,6 +162,8 @@ module Model = {
     display: Evaluation(Calc.Pending),
     theorems: Theorems.Model.init,
     request_gen: 0,
+    request_statics: None,
+    checked: Calc.Pending,
   };
 
   let probe_results = (model: t): option(Sample.Map.t) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -207,6 +397,8 @@ module Update = {
           display,
           theorems,
           request_gen,
+          request_statics,
+          checked,
         }: Model.t,
       ) => {
     // Check whether settings / elab / targets have changed
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -243,6 +435,7 @@ module Update = {
     let new_request =
       Calc.is_new(elab) || Calc.is_new(settings) || Calc.is_new(targets);
     let request_gen = new_request ? request_gen + 1 : request_gen;
+    let request_statics = new_request ? Some(statics) : request_statics;
 
     /* Previous incremental map, if the last evaluation produced one. Pull
      * from the saved field so it survives intermediate pending states
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · `checked` pairs a completed result with its request's statics.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="`checked` pairs a completed result with its request's statics." baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -387,6 +580,14 @@ module Update = {
         };
       };
 
+    let checked =
+      switch (result, request_statics, checked) {
+      | (NewValue(ProgramResult.ResultOk({state, _})), Some(statics), _) =>
+        Calc.NewValue(Some((statics, dynamics_of_state(state))))
+      | (_, _, Calculated(checked)) => Calc.OldValue(checked)
+      | (_, _, Pending) => Calc.NewValue(None)
+      };
+
     let incr_eval =
       incr_eval
       |> {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · Theorems are checked from `checked`, and the cell stepper is recalculated.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="Theorems are checked from `checked`, and the cell stepper is recalculated." baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -447,18 +648,29 @@ module Update = {
            )
         |> Calc.save
         |> (x => Model.Evaluation(x));
-      };
-
-    // HACK[Matt]: say that statics is updated iff dynamics is updated
-    let statics: Calc.t('a) =
-      switch (dynamics) {
-      | NewValue(_) => NewValue(statics)
-      | OldValue(_) => OldValue(statics)
+      /* A new program starts its proof over. */
+      | Stepper(cell) =>
+        let cell =
+          Calc.is_new(elab) ? CellStepper.init(Calc.get_value(elab)) : cell;
+        Model.Stepper(
+          CellStepper.calculate(~settings=Calc.get_value(settings), cell),
+        );
       };
 
     let theorems =
       Calc.get_value(settings).dynamics
-        ? theorems |> Theorems.Update.calculate(~statics, ~dynamics)
+        ? Theorems.Update.calculate(
+            ~settings,
+            ~statics=Calc.map(_ => statics, elab),
+            ~checked,
+            ~checking=
+              switch (Calc.get_value(result)) {
+              | ResultPending(_) => true
+              | ResultOk(_)
+              | ResultFail(_) => false
+              },
+            theorems,
+          )
         : theorems;
 
     (
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -476,6 +688,8 @@ module Update = {
         display,
         theorems,
         request_gen,
+        request_statics,
+        checked: checked |> Calc.save,
       }: Model.t
     );
   };
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -141,6 +324,13 @@ module Update = {
         display: Evaluation(Calculated(Some((exp, editor)))),
       };
     | (EvalEditorAction(_), _) => model |> Updated.raise_invalid_action
+    | (TheoremsAction(action), _) =>
+      let* theorems =
+        Theorems.Update.update(~settings, action, model.theorems);
+      {
+        ...model,
+        theorems,
+      };
     | (UpdateResult(gen, _), _)
     | (UpdateStreamingEval(gen, _), _)
     | (MergeStreamingEval(gen, _), _) when gen != model.request_gen =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -485,7 +699,9 @@ module Selection = {
   open Cursor;
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
-    | Evaluation(CodeSelectable.Selection.t);
+    | Evaluation(CodeSelectable.Selection.t)
+    | Stepper(StepperView.Focus.t)
+    | Theorems(Theorems.Focus.t);
 
   let get_cursor_info =
       (~inject, ~selection: t, mr: Model.t): cursor(Update.t) =>
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · Cursor info for the cell stepper and the theorem steppers.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="Cursor info for the cell stepper and the theorem steppers." baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -498,7 +714,24 @@ module Selection = {
           editor,
         );
       Update.EvalEditorAction(ci);
+    | (Stepper(focus), Stepper(cell)) =>
+      let+ ci =
+        StepperView.Focus.get_cursor_info(
+          ~inject=x => inject(Update.StepperAction(x)),
+          ~focus,
+          cell.stepper,
+        );
+      Update.StepperAction(ci);
     | (Evaluation(_), _) => Cursor.empty
+    | (Stepper(_), _) => Cursor.empty
+    | (Theorems(focus), _) =>
+      let+ ci =
+        Theorems.Focus.get_cursor_info(
+          ~inject=x => inject(Update.TheoremsAction(x)),
+          ~focus,
+          mr.theorems,
+        );
+      Update.TheoremsAction(ci);
     };
 };
 
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -508,7 +741,9 @@ module View = {
 
   type event =
     | MakeActive(Selection.t)
-    | JumpTo(Id.t);
+    | JumpTo(Id.t)
+    /* Focus leaves the result for the cell's editor. */
+    | ReturnToEditor;
 
   let error_msg = (err: ProgramResult.error) =>
     switch (err) {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -536,6 +771,7 @@ module View = {
         ~signal: event => Ui_effect.t(unit),
         ~inject: Update.t => Ui_effect.t(unit),
         ~selected,
+        ~locked,
         result: ProgramResult.t(ProgramResult.inner),
         editor: option(('a, CodeSelectable.Model.t)),
       ) => {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -598,6 +843,7 @@ module View = {
         ~signal,
         ~inject,
         ~selected: option(Selection.t),
+        ~locked,
         model: Model.t,
       ) =>
     switch (model.display) {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -661,7 +957,11 @@ module View = {
            | `JustTheorems
            | `Custom(Node.t)
          ]=`EvalResults,
-        ~locked as _: bool,
+        ~locked: bool,
+        /* Writes a patch into the cell's program. */
+        ~edit_syntax: Haz3lcore.EditorTransform.patch => Ui_effect.t(unit),
+        /* The cell's editor, which theorem steppers splice into. */
+        ~main_editor: CodeEditable.Channel.t,
         model: Model.t,
       ) =>
     switch (result_kind) {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · The theorem steppers' view and its wiring.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="The theorem steppers' view and its wiring." baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -671,20 +971,35 @@ module View = {
     | `JustTheorems when globals.settings.core.dynamics =>
       let result =
         result_kind == `JustTheorems
-          ? [] : footer(~globals, ~signal, ~inject, ~selected, model);
+          ? [] : footer(~globals, ~signal, ~inject, ~selected, ~locked, model);
       let test_overlay = (editor: Haz3lcore.Editor.t) =>
         switch (Model.test_results(model)) {
         | Some(result) => [
             test_result_layer(
               ~font_metrics=globals.font_metrics,
-              ~measured=editor.syntax.measured,
+              ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
               result,
             ),
           ]
         | None => []
         };
       let theorems =
-        result_kind == `NoTheorems ? [] : Theorems.View.view(model.theorems);
+        result_kind == `NoTheorems
+          ? []
+          : Theorems.View.view(
+              ~globals,
+              ~take_focus=f => signal(MakeActive(Theorems(f))),
+              ~return_to_editor=signal(ReturnToEditor),
+              ~inject=a => inject(TheoremsAction(a)),
+              ~selected=
+                switch (selected) {
+                | Some(Theorems(f)) => Some(f)
+                | _ => None
+                },
+              ~edit_syntax,
+              ~main_editor,
+              model.theorems,
+            );
       let theorems =
         List.is_empty(theorems)
           ? [] : [WebUtil.div_c("theorems", theorems)];
```

</details>

<details open>
<summary><code>src/web/www/style.css</code></summary>

<!-- changetour:hunk file="src/web/www/style.css" baseBlob="340b4e641728bfb10bb85238f7f039b6f91ce61c" -->

```diff
@@ -21,6 +21,7 @@
 @import "style/test-panel.css";
 @import "style/cell.css";
 @import "style/dynamics.css";
+@import "style/stepper.css";
 @import "style/toggle.css";
 @import "style/theorems.css";
 @import "style/hsod.css";
```

</details>

<details>
<summary><code>src/web/www/style/stepper.css</code> · stepper.css: the stepper's styles.</summary>

<!-- changetour:hunk file="src/web/www/style/stepper.css" summary="stepper.css: the stepper's styles." baseBlob="042faacea00b47b5d07f4facf3524928d68d6f4e" -->

```diff
@@ -0,0 +1,909 @@
+/* STEPPER */
+
+.stepper {
+  display: flex;
+  flex-direction: column;
+  gap: 0;
+  padding: 0;
+}
+
+.step-border {
+  padding: 0.5em;
+  padding-left: 1.2em;
+  border-top: 1px dotted var(--cell-result-border);
+  display: flex;
+  flex-direction: column;
+  gap: 0.5em;
+}
+
+.step-border.hidden {
+  background-color: var(--cell-result-hidden);
+}
+
+.step-display {
+  display: flex;
+  flex-direction: row;
+  gap: 0.5em;
+}
+
+.step-output {
+  flex-grow: 1;
+}
+
+.stepper-controls {
+  display: flex;
+  flex-direction: row;
+  gap: 0.5em;
+}
+
+.stepper .subtle-button {
+  opacity: 0;
+  cursor: pointer;
+  border-radius: 2rem;
+  -webkit-transition: all 0.3s;
+  -moz-transition: all 0.3s;
+  -o-transition: all 0.3s;
+  -ms-transition: all 0.3s;
+  transition: all 0.3s;
+}
+
+.stepper .subtle-button:hover {
+  opacity: 1;
+}
+
+*:hover > .subtle-button {
+  opacity: 1;
+}
+
+/* Inline chips get their spacing from the wrapper's own padding; the
+ * main-editor gutter (`#main .code-editor { padding-left: 1em }`,
+ * reserved for when line numbers are off) doesn't apply here. */
+#main .inline-editor-wrapper .code-editor {
+  padding-left: 0;
+}
+
+/* The hexagon is drawn by ::before rather than by clipping the wrapper:
+ * clip-path would also clip the editor's context menu and its backdrop. The
+ * transparent border keeps the wrapper the size it was with the real one. */
+.inline-editor-wrapper {
+  position: relative;
+  padding: 0.2em 0.5em 0.2em 0.5em;
+  border: 1px solid transparent;
+}
+
+/* Positioned with z-index auto, so it paints under the editor's (positioned)
+ * code-container, which comes later in the tree. */
+.inline-editor-wrapper::before {
+  content: "";
+  position: absolute;
+  inset: -1px;
+  pointer-events: none;
+  background-color: var(--light-page-color);
+  border: 1px dotted var(--cell-result-border);
+  clip-path: polygon(
+    0.5em 0%,
+    calc(100% - 0.5em) 0%,
+    100% 50%,
+    calc(100% - 0.5em) 100%,
+    0.5em 100%,
+    0% 50%
+  );
+}
+
+/* PROVER */
+
+/* A broken step's repair buttons, in its popup. */
+.proof-button {
+  cursor: pointer;
+  pointer-events: all;
+  background-color: var(--surface-accent-strong);
+  color: var(--text-sunken) !important;
+  padding: 0.2em 0.5em;
+  border-radius: 0.2em;
+  white-space: nowrap;
+}
+
+/* The write box: tabs over a code box, under the goal of an unfinished
+ * chain. Indented to line up with the goal's text past the `≡`. */
+.write-box {
+  position: relative;
+  padding: 0.3em 1.5em 0.4em 2.6em;
+  display: flex;
+  flex-direction: column;
+  gap: 0.25em;
+}
+
+/* Writing a selected part's replacement, the box moves right of the part,
+ * an arrow running to it from the part. 3.3em in is the goal's first
+ * column: the box's padding and its input's. */
+.write-box {
+  transition: padding-left 0.4s ease-in-out;
+}
+
+/* The box keeps room for its tabs and some text, so near the right of a
+ * long goal it stops short of the part, the arrow running into it. */
+.write-box.replacing {
+  padding-left: min(calc(3.3em + var(--shift)), calc(100% - 1.5em - 22em));
+}
+
+.write-arrow {
+  position: absolute;
+  left: 3.3em;
+  top: -10px;
+  overflow: visible;
+  pointer-events: none;
+  fill: none;
+  stroke: var(--cell-result-text);
+  stroke-width: 1.5;
+  stroke-dasharray: 4 3;
+  animation: write-arrow-in 0.6s ease-in both;
+}
+
+@keyframes write-arrow-in {
+  0%,
+  50% {
+    opacity: 0;
+  }
+  100% {
+    opacity: 1;
+  }
+}
+
+.box-tabs {
+  display: flex;
+  flex-direction: row;
+  align-items: flex-end;
+  gap: 1.1em;
+  font-family: var(--ui-font);
+  font-size: 0.8em;
+  font-weight: 600;
+  color: var(--text-muted);
+}
+
+.box-tab {
+  white-space: nowrap;
+  cursor: pointer;
+  padding-bottom: 2px;
+  border-bottom: 2px solid transparent;
+}
+
+.box-tab:hover {
+  color: var(--cell-result-text);
+}
+
+.box-tab.on {
+  color: var(--stepper-condition-text);
+  border-bottom-color: var(--stepper-condition-text);
+}
+
+/* What a tab shows under the tabs, at least as tall as the Write tab's
+ * box, so switching tabs doesn't move what is below. */
+.box-body {
+  display: flex;
+  flex-direction: column;
+  gap: 0.25em;
+  min-height: 2.2em;
+}
+
+/* Above the arrow, which near the right of a long goal ends inside the
+ * box. */
+.box-input {
+  position: relative;
+  z-index: 1;
+  display: flex;
+  flex-direction: row;
+  align-items: center;
+  gap: 0.6em;
+  background-color: var(--light-page-color);
+  border: 1px solid var(--border-default);
+  border-radius: 6px;
+  padding: 0.25em 0.6em;
+}
+
+.box-editor {
+  position: relative;
+  flex-grow: 1;
+  min-width: 4em;
+}
+
+#main .box-editor .code-editor {
+  padding-left: 0;
+}
+
+/* An empty box draws no hole: it shows what Tab takes instead. */
+.box-editor.empty .empty-hole {
+  visibility: hidden;
+}
+
+/* What Tab takes, faded behind an empty box. */
+.box-ghost {
+  position: absolute;
+  inset: 0 auto auto 0;
+  pointer-events: none;
+  opacity: 0.45;
+}
+
+.box-hint {
+  display: flex;
+  align-items: center;
+  gap: 0.35em;
+  font-family: var(--ui-font);
+  font-size: 0.75em;
+  color: var(--text-muted);
+  white-space: nowrap;
+}
+
+.box-key {
+  font-size: 0.9em;
+  border: 1px solid var(--cell-result-border);
+  border-radius: 3px;
+  padding: 0 0.35em;
+  color: var(--cell-result-text);
+  background-color: var(--cell-result);
+}
+
+.box-hint-none {
+  color: var(--text-error-strong);
+}
+
+/* What Enter would write: a step's lozenge, dashed, as it isn't written
+ * yet. */
+.write-preview {
+  font-family: var(--ui-font);
+  font-size: 0.8em;
+  padding: 0 0.4em;
+  border: 1px dashed var(--stepper-lozenge-border);
+  border-radius: 0.3em;
+  background-color: var(--stepper-lozenge-bkg);
+  color: var(--cell-result-text);
+  white-space: nowrap;
+  /* So that the lozenge doesn't change width with each key. */
+  min-width: 7em;
+  text-align: center;
+}
+
+.write-preview.searching,
+.write-preview.checking {
+  color: var(--text-muted);
+}
+
+/* Under the box: the goal each use of a rule gives, or the names the
+ * text completes to. */
+.box-items {
+  display: flex;
+  flex-direction: column;
+  background-color: var(--light-page-color);
+  border: 1px solid var(--cell-result-border);
+  border-radius: 6px;
+  overflow: hidden;
+}
+
+.box-item {
+  display: flex;
+  flex-direction: row;
+  justify-content: space-between;
+  align-items: center;
+  gap: 1em;
+  padding: 0.2em 0.6em;
+  cursor: pointer;
+  border-top: 1px solid var(--cell-result);
+}
+
+.box-item:first-child {
+  border-top: none;
+}
+
+.box-item.on {
+  background-color: var(--stepper-lozenge-bkg);
+}
+
+.box-item-rule,
+.box-item-note {
+  font-family: var(--ui-font);
+  font-size: 0.75em;
+  white-space: nowrap;
+  color: var(--cell-result-text);
+}
+
+/* A step on offer, not written: dashed, like the write preview. */
+.box-item-rule {
+  padding: 0 0.4em;
+  border: 1px dashed var(--stepper-lozenge-border);
+  border-radius: 0.3em;
+  background-color: var(--stepper-lozenge-bkg);
+}
+
+/* A context menu opened inside a proof (in a form's argument or the
+ * write box) shares the proof's stacking context, so it
+ * and its backdrop are raised above the proof's step panels. */
+.cell-result .context-menu-backdrop {
+  z-index: calc(var(--proof-step-panel-z) + 1);
+}
+
+.cell-result .context-menu {
+  z-index: calc(var(--proof-step-panel-z) + 2);
+}
+
+/* STEPPER (OLD) */
+
+.stepper-justification {
+  width: 260px;
+}
+
+.substituted {
+  text-decoration: line-through;
+  color: var(--text-default);
+}
+
+/* TILES */
+
+.overlays .child-line {
+  /* To make it align to shard shadows */
+  translate: 0 0.02px;
+}
+
+.step-next > svg.shard > path,
+.step-next > svg.shard > path *:not(.EmptyHole *, .EmptyHole) {
+  fill: var(--step-next-fill) !important;
+  cursor: pointer;
+}
+.step-refl > svg.shard > path,
+.step-refl > svg.shard > path *:not(.EmptyHole *, .EmptyHole) {
+  fill: var(--exp-ap) !important;
+  cursor: pointer;
+}
+
+/* What the step below acts on: a line in the color of the C a focus
+   opens, drawn under the text rather than as a plate, and not clickable,
+   so it can't be taken for an offered step. It sits above projectors,
+   whose boxes would otherwise hide it under a folded name. */
+.step-acts-on {
+  pointer-events: none;
+  box-sizing: border-box;
+  border-bottom: 2px solid var(--stepper-arm);
+  z-index: calc(var(--projector-hover-z) + 1);
+}
+
+/* Where the suggestion the user is choosing would act: dashed, as it
+   isn't written yet. */
+.step-previewing {
+  pointer-events: none;
+  box-sizing: border-box;
+  border-bottom: 2px dashed var(--stepper-arm);
+  z-index: calc(var(--projector-hover-z) + 1);
+}
+
+/* The same line under all of a read-only goal, which has no overlays. */
+.step-acts-on-whole .code-text {
+  text-decoration: underline 2px var(--stepper-arm);
+  text-underline-offset: 0.3em;
+}
+
+.step-next > svg > path.child-line {
+  stroke: var(--border-success-muted);
+}
+.step-refl > svg > path.child-line {
+  stroke: var(--border-typ);
+}
+
+.step-next > svg.shard {
+  pointer-events: all;
+  cursor: pointer;
+  z-index: var(--stepper-interactive-z) !important;
+  filter: drop-shadow(1px 1px var(--shadow-success-muted)) !important;
+}
+.step-refl > svg.shard {
+  pointer-events: all;
+  cursor: pointer;
+  z-index: var(--stepper-interactive-z) !important;
+  filter: drop-shadow(1px 1px var(--shadow-typ)) !important;
+}
+
+/* In high contrast the plate cannot carry the highlight on its own. The ink
+   sits at an extreme, so a fill far enough from the page to read as a
+   highlight is also close enough to the text to bury it; and a green fill on
+   a neutral page is no highlight at all to a reader who cannot see the hue.
+   So the plate stays beside the page (the Colors slide pins it per scheme)
+   and the highlight moves to a stroke, which costs the text on it nothing.
+
+   `--hazel-contrast` is published by the Colors slide for exactly this (see
+   ../README.md). Gating on it is what keeps the regular schemes pixel-identical. */
+@container style(--hazel-contrast: high) {
+  .step-next > svg.shard > path {
+    stroke: var(--border-success);
+    stroke-width: 1.5px;
+  }
+}
+
+.cell-result .code {
+  pointer-events: none;
+}
+
+/* STEPPER SETTINGS */
+
+.settings-modal {
+  position: fixed;
+  top: 50%;
+  left: 50%;
+  transform: translate(-50%, -50%);
+  width: 300px;
+  max-width: 100%;
+  max-height: 100%;
+  background-color: var(--light-page-color);
+  border-radius: 0.4em;
+  z-index: var(--modal-z);
+  box-sizing: border-box;
+  padding: 1em;
+}
+
+.settings-modal-top {
+  justify-content: right;
+  display: flex;
+}
+
+.modal-back {
+  z-index: var(--modal-back-z);
+  position: fixed;
+  top: 0;
+  left: 0;
+  width: 100%;
+  height: 100%;
+  background-color: var(--SHADOW);
+}
+
+.settings-toggle .toggle-switch {
+  margin-right: 1em;
+}
+
+.settings-toggle {
+  margin-bottom: 0.3em;
+}
+
+.settings-modal .icon:hover svg {
+  animation: wobble 0.6s ease 0s 1 normal forwards;
+  transform: scale(130%);
+  filter: brightness(1.1);
+}
+
+.settings-modal .icon {
+  cursor: pointer;
+  color: var(--text-muted);
+  height: 20px;
+  left: 7px;
+  bottom: 7px;
+}
+
+.settings-modal .icon svg {
+  fill: var(--text-muted);
+}
+
+.settings-modal .icon.disabled {
+  opacity: 0.35;
+}
+
+.settings-modal .icon.disabled:hover svg {
+  transform: scale(100%);
+  cursor: not-allowed;
+}
+
+/* A row with no goal: an empty slot, its row drawn as waiting. */
+.step-placeholder {
+  min-height: 1.2em;
+}
+
+/* Per-row status (see StepperView.View.Row) shows on the step's lozenge:
+ * a red border for a broken step, a dotted lighter red one for a step
+ * waiting on a broken step above. Clicking it opens a popup with the
+ * message and repair actions. The lozenges line up on the right, so they
+ * are the proof's status column; nothing else marks the row. Status never
+ * changes the proof's layout. */
+.step-border {
+  position: relative;
+}
+
+/* A goal not established yet: borrowed from the row above while its step
+ * is checked, or still to be proven by the body of the form above. */
+.step-border.goal-pending > .step-display > .step-output {
+  opacity: 0.5;
+}
+
+/* Under a broken step the checker passes its goal through unchanged.
+ * The row still shows it, as every row shows a goal, but faded with its
+ * `≡`: nothing has reached it. Why is on the broken step's lozenge. */
+.step-border.after-broken > .step-display > .step-output,
+.step-border.after-broken > .step-display > .equiv {
+  opacity: 0.4;
+}
+
+/* A check usually lands within a moment, so a borrowed goal fades only
+ * if it doesn't. */
+.step-border.checking > .step-display > .step-output {
+  animation: checking-fade 0.3s ease-in 0.4s both;
+}
+
+@keyframes checking-fade {
+  from {
+    opacity: 1;
+  }
+  to {
+    opacity: 0.5;
+  }
+}
+
+/* Shown only if the check takes a while. Hidden rather than faded: a
+ * lozenge is never translucent. */
+.write-preview.checking {
+  animation: checking-show 0s linear 0.4s both;
+}
+
+@keyframes checking-show {
+  from {
+    visibility: hidden;
+  }
+  to {
+    visibility: visible;
+  }
+}
+
+/* Blocked rows keep rendering (never dropped); grey the goal so the
+ * chain visibly reads as "on hold" below the break. The lozenge stays
+ * opaque: its dotted border says it's blocked. Opacity does not affect
+ * layout. */
+.step-border.blocked > .step-display > :not(.step-transition) {
+  opacity: 0.5;
+}
+
+/* The justification wrapper anchors the popup. When the row has
+ * something to explain, it reads as a button and toggles the popup via
+ * :focus-within (the popup is inside the wrapper, so clicking a repair
+ * button keeps focus within it and the click lands). */
+.step-justification-wrap {
+  position: relative;
+  display: flex;
+  align-items: center;
+  border: 1px solid var(--stepper-lozenge-border);
+  border-radius: 0.3em;
+  padding: 0 0.4em;
+  background-color: var(--stepper-lozenge-bkg);
+}
+
+/* A hole or a chain's end has no step to justify: its wrap holds only
+ * the stepper's controls, so it draws no lozenge. */
+.step-justification-wrap:has(> .missing-step-justification) {
+  border: none;
+  padding: 0;
+  background-color: transparent;
+}
+
+/* ---- Transition-aligned justifications ----
+ *
+ * A justification lives semantically between two steps: it explains how
+ * the expression above becomes the expression below. So it renders
+ * offset half a step down, sitting on the boundary line between the two
+ * rows. The offset is a pure transform: the wrap still occupies its
+ * original slot in the row's flex layout, so expression width, row
+ * heights, and selection geometry are untouched (and the popup anchor
+ * moves with it).
+ *
+ * 50% = half the band's own height (from row-center to the content's
+ * bottom edge), + 0.5em = the row's bottom padding, landing the band's
+ * center on the next row's border-top. */
+.step-display > .step-transition {
+  /* Into the row's right padding, so the trash can after the lozenge
+   * sits in a column of its own, clear of any block's C. */
+  margin-right: -0.5em;
+  display: flex;
+  flex-direction: row;
+  align-items: center;
+  gap: 0.3em;
+  transform: translateY(calc(50% + 0.5em));
+  z-index: 1;
+  /* Sit on the separator line: an opaque background, padded on the left,
+   * so the line reads as interrupted by the label ("——— eval 🗑") rather
+   * than struck through it. */
+  background-color: var(--cell-result);
+  padding-left: 0.4em;
+}
+
+/* Per-row delete: rides the transition band next to the justification.
+ * Subtle until the row is hovered — it's a destructive affordance, not
+ * information. Hover is keyed to the row's own display line (not
+ * .step-border, which for forall wraps every nested row and
+ * would light up all the trash cans at once). */
+.step-transition .step-delete {
+  opacity: 0;
+  transition: opacity 0.1s ease-in;
+  cursor: pointer;
+}
+
+.step-display:hover .step-delete {
+  opacity: 0.6;
+}
+
+.step-transition .step-delete:hover {
+  opacity: 1;
+}
+
+/* Nested steppers (forall bodies, target-box rows) sit
+ * inside their parent row's .step-border, which insets them on the
+ * right by its padding, compounding per nesting level. Cancel the
+ * parent's inset, so every row's right edge (and with it the transition
+ * band and its lozenge) lies flat on one column. */
+.step-border .stepper {
+  margin-right: -0.5em;
+}
+
+/* The trailing row's justification hangs half a step below the last
+ * row; give it room instead of clipping — but only when nothing follows
+ * (inside a target box the "⋯" row comes next, and the band should sit
+ * on the shared boundary, not float above it). */
+.stepper:last-child {
+  padding-bottom: 1.2em;
+}
+
+.step-justification-wrap.has-popup {
+  cursor: pointer;
+  border-color: var(--step-indicator-broken);
+  background-color: var(--stepper-lozenge-broken-bkg);
+}
+
+/* Only the blocked row's own lozenge: a blocked block's nested rows have
+ * statuses of their own. */
+.step-border.blocked > .step-display .step-justification-wrap.has-popup,
+.step-border.blocked
+  > .step-block
+  > .step-transition
+  .step-justification-wrap.has-popup {
+  border-style: dotted;
+  border-color: var(--step-indicator-blocked);
+  background-color: var(--stepper-lozenge-blocked-bkg);
+}
+
+.step-justification-wrap.has-popup:focus {
+  outline: none;
+}
+
+.step-error-popup {
+  display: none;
+  position: absolute;
+  bottom: calc(100% + 0.4em);
+  right: 0;
+  z-index: var(--stepper-interactive-z);
+  flex-direction: row;
+  align-items: center;
+  flex-wrap: wrap;
+  gap: 0.3em;
+  width: max-content;
+  max-width: 26em;
+  padding: 0.5em 0.75em;
+  border: 1px solid var(--step-indicator-broken);
+  border-radius: 0.3em;
+  background-color: var(--test-panel-bkg);
+  box-shadow: 0 2px 8px var(--menu-shadow);
+  font-size: 0.85em;
+  cursor: default;
+}
+
+.step-border.blocked > .step-display .has-popup > .step-error-popup,
+.step-border.blocked
+  > .step-block
+  > .step-transition
+  .has-popup
+  > .step-error-popup {
+  border-color: var(--step-indicator-blocked);
+}
+
+.step-justification-wrap.has-popup:focus-within > .step-error-popup {
+  display: flex;
+}
+
+/* A row with no goal keeps the ≡ slot for column alignment but doesn't
+ * show it. */
+.equiv.equiv-hidden {
+  visibility: hidden;
+}
+
+/* A missing step's justification: the transition out of the row is not
+ * yet known. */
+.missing-step-justification {
+  display: flex;
+  flex-direction: row;
+  align-items: center;
+  gap: 0.3em;
+}
+
+.step-unknown {
+  opacity: 0.6;
+  font-weight: bold;
+  padding: 0 0.3em;
+}
+
+/* Read-only fallback for a wrapping form's argument (cell-level stepper,
+ * or a moment when the backing segment can't be spliced). Without
+ * `.inline-editor-wrapper`'s chrome: an editor-looking box that
+ * cannot be typed into reads as broken. */
+.proof-form-arg-static {
+  padding: 0.2em 0;
+}
+
+/* Prover: a step's block ------------------------------------------------
+ *
+ * A step with goals of its own (a form's body) or with side conditions
+ * shown open draws a block in place of
+ * the line to the next row: a C open to the right, with the step's
+ * lozenge on its top edge, in the column the other lozenges use. Each
+ * section is a C: a bar naming what it adds, over a light slot holding
+ * a stepper aiming at `true`. Goals the step creates are dark sections,
+ * side conditions mid-tone ones, before them. */
+.step-border.has-block {
+  padding-bottom: 0;
+}
+
+/* The block is the step, so the row after it draws no line of its own. */
+.step-border.has-block + .step-border {
+  border-top-color: transparent;
+}
+
+.step-block {
+  position: relative;
+  display: flex;
+  flex-direction: column;
+  gap: 3px;
+  margin: 0.6em 0 0.4em -0.7em;
+}
+
+/* On the block's top edge, half over the block, where the step's line
+ * would be. The lozenge inside carries its own border and fill. */
+.step-block > .step-transition {
+  position: absolute;
+  top: 0;
+  right: -0.5em;
+  transform: translateY(-50%);
+  z-index: 1;
+  display: flex;
+  flex-direction: row;
+  align-items: center;
+  gap: 0.3em;
+}
+
+.step-block > .step-transition .step-delete {
+  opacity: 0;
+}
+
+.step-block > .step-transition:hover .step-delete,
+.step-border.has-block > .step-display:hover + .step-block .step-delete {
+  opacity: 0.6;
+}
+
+
+/* A C stops short of the row's edge, leaving the trash cans' column
+ * clear; its slots run on to the edge, so rows nested in them keep the
+ * lozenge column of the rows outside. */
+.step-section {
+  padding: 0 0 8px 16px;
+  margin-right: 22px;
+  border-radius: 8px 0 0 8px;
+}
+
+.step-section > .step-slot {
+  margin-right: -22px;
+}
+
+.step-section.arm {
+  background-color: var(--stepper-arm);
+  color: var(--stepper-arm-text);
+}
+
+.step-section.condition {
+  background-color: var(--stepper-condition);
+  color: var(--stepper-condition-text);
+}
+
+.step-section-bar,
+.step-arm-bar {
+  display: flex;
+  flex-direction: row;
+  flex-wrap: wrap;
+  align-items: center;
+  gap: 0.6em;
+  padding: 0.4em 0.6em 0.3em 0;
+}
+
+.step-section-bar {
+  font-size: 0.8em;
+  font-weight: 600;
+  cursor: pointer;
+}
+
+/* A dark bar reads as a sentence: the step's keyword in bold, then plain
+ * words between the editors onto the proof text and the code the checker
+ * derived. Words are the UI font at the bar's size; code, editable or
+ * not, is the code font at its own. */
+.step-arm-bar {
+  gap: 0.4em;
+  font-family: var(--ui-font);
+  font-size: 0.85em;
+}
+
+.step-arm-keyword {
+  font-weight: 700;
+}
+
+.step-arm-word {
+  white-space: nowrap;
+}
+
+/* The code in a bar is the code font at the size goals use, against the
+ * bar's smaller words. */
+.step-arm-bar .step-arm-code,
+.step-arm-bar .inline-editor-wrapper {
+  font-size: calc(1em / 0.85);
+}
+
+/* Code printed in a dark bar takes the bar's light text, all tokens
+ * alike. Editable chips keep their own colours. */
+.step-arm-code * {
+  color: var(--stepper-arm-text) !important;
+}
+
+.step-slot {
+  background-color: var(--cell-result);
+  color: var(--text-default);
+  border-radius: 7px 0 0 7px;
+}
+
+.step-slot > .stepper:first-child > .step-border:first-child {
+  border-top-color: transparent;
+}
+
+/* A focus's steps: not an arm but a box below the goal, moved right to
+ * the part it rewrites, with an arrow running to it from that part, as
+ * the write box does. */
+.step-focus {
+  position: relative;
+  padding: 50px 0 0.4em 0.7em;
+}
+
+.step-focus > .write-arrow {
+  left: calc(3.3em + 0.7em);
+  top: 0;
+}
+
+.step-focus-box {
+  margin-left: min(var(--shift), calc(100% - 22em));
+  background-color: var(--cell-result);
+  border: 1px solid var(--stepper-lozenge-border);
+  border-radius: 6px;
+  padding: 0 0.5em;
+}
+
+/* A side condition left collapsed: a dot on the step's line, with its
+ * kind's icon. Red while unproven. */
+.condition-dot {
+  width: 15px;
+  height: 15px;
+  box-sizing: border-box;
+  border-radius: 50%;
+  border: 1.5px solid var(--stepper-condition-text);
+  background-color: var(--stepper-condition);
+  color: var(--stepper-condition-text);
+  font: 600 11px/13px var(--ui-font), sans-serif;
+  text-align: center;
+  cursor: pointer;
+}
+
+.condition-dot.unproven {
+  border-color: var(--border-error-strong);
+  background-color: var(--border-error);
+  color: var(--light-page-color);
+}
+
+.condition-hint {
+  font-size: 0.8em;
+  opacity: 0.7;
+}
+
+.target-step .step-output,
+.condition-missing .step-unknown {
+  opacity: 0.5;
+}
```

</details>

<details open>
<summary><code>src/web/www/style/variables.css</code> · Stepper colours: broken, blocked, arms and side conditions.</summary>

<!-- changetour:hunk file="src/web/www/style/variables.css" summary="Stepper colours: broken, blocked, arms and side conditions." baseBlob="e0f9e01ccbe050b47025aecd4c12faf70d5adc81" -->

```diff
@@ -72,6 +72,27 @@
   --RT1: oklch(60% 0.25 350); /* stroke */
   --RT2: oklch(40% 0.25 350); /* active stroke */
 
+  /* Stepper per-row status, drawn on the step's lozenge: red for a broken
+     step, a lighter red, dotted, for one waiting on a broken step above. */
+  --step-indicator-broken: var(--border-error);
+  --step-indicator-blocked: oklch(75% 0.16 30);
+
+  /* A step's block: dark sections for the goals a step creates, mid-tone
+     ones for its side conditions. */
+  --stepper-arm: var(--ci-icon-bkg);
+  --stepper-arm-text: var(--light-page-color);
+  --stepper-condition: oklch(78% 0.045 90);
+  --stepper-condition-text: oklch(33% 0.04 90);
+  /* Every step's lozenge: the shape a step with an error already has
+     (`.has-popup`), in the arm colour. */
+  --stepper-lozenge-border: color-mix(in srgb, var(--ci-icon-bkg) 70%, var(--cell-result));
+  --stepper-lozenge-bkg: color-mix(in srgb, var(--ci-icon-bkg) 12%, var(--cell-result));
+  /* A status lozenge's fill is opaque, mixed into the stepper's own
+     background, so it reads the same on a row's line and on a block's
+     dark top edge. */
+  --stepper-lozenge-broken-bkg: color-mix(in srgb, var(--step-indicator-broken) 12%, var(--cell-result));
+  --stepper-lozenge-blocked-bkg: color-mix(in srgb, var(--step-indicator-blocked) 12%, var(--cell-result));
+
   /* Proof sort */
   --token-proof: oklch(55% 0.17 150);
   --shard-caret-proof: oklch(from var(--token-proof) 95% calc(c/4) h);
```

</details>

## The stepper edits the program by patches

A picked step, a deleted row or an edit in a sub-editor is an `EditorTransform` patch on the cell's zipper. A patch rewrites one expression or proof node by id, or removes a proof step together with its `;`. It splices the result back into the segment, lays out the edited proof again, and puts back the user's whitespace and comments. Because it goes through the main editor, undo covers it. `CellEditor` gets a `PatchMainEditor` action, and the exercise modes route it like other edits.

<details open>
<summary><code>src/haz3lcore/EditorTransform.re</code> · EditorTransform.re: patches, splicing, reflow and keeping whitespace.</summary>

<!-- changetour:hunk file="src/haz3lcore/EditorTransform.re" highlights="new:1-44" summary="EditorTransform.re: patches, splicing, reflow and keeping whitespace." baseBlob="a97616dcbaccd9fcba74d10b26429198f4fef37f" -->

```diff
@@ -0,0 +1,904 @@
+open Language;
+open Util;
+
+/* A rewrite of one sub-term, routed through editor actions. It targets
+ * either an expression or a proof node (proofs sit inside `Theorem`
+ * expressions and have their own id space). */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type patch =
+  | ExpPatch({
+      target_id: option(Id.t),
+      replacement: Exp.t,
+      /* When set, pretty-print just the replacement after splicing it in.
+       * Defaults on. */
+      reflow: bool,
+    })
+  | ProofPatch({
+      target_id: Id.t,
+      replacement: Proof.t,
+      /* When set, lay out the new steps in the proof of the theorem the
+       * replacement is in (see `Reflow.proof` and `Keep`). Defaults on. */
+      reflow: bool,
+    })
+  /* Remove a proof step, with its `;`, from its enclosing `Seq`, or
+   * replace it with a hole when it is the whole proof. */
+  | ProofRemovePatch({target_id: Id.t});
+
+let mk_patch = (~target_id=?, ~reflow=true, replacement: Exp.t): patch =>
+  ExpPatch({
+    target_id,
+    replacement,
+    reflow,
+  });
+
+let mk_proof_patch =
+    (~target_id: Id.t, ~reflow=true, replacement: Proof.t): patch =>
+  ProofPatch({
+    target_id,
+    replacement,
+    reflow,
+  });
+
+let mk_proof_remove_patch = (~target_id: Id.t): patch =>
+  ProofRemovePatch({target_id: target_id});
+
+/* Replacing the sub-term with a given id. Each replacement returns the
+ * term it replaced and the new root, or None when no sub-term has the id
+ * (it may have gone since the patch was made). */
+module Rewrite = {
+  let replace = (~map_term, ~rep_id, ~target_id: Id.t, replacement, root) => {
+    let replaced = ref(None);
+    let root =
+      map_term(
+        (cont, node) =>
+          if (Id.equal(rep_id(node), target_id)) {
+            replaced := Some(node);
+            replacement;
+          } else {
+            cont(node);
+          },
+        root,
+      );
+    Option.map(~f=old => (old, root), replaced^);
+  };
+
+  /* With no `target_id`, replaces the root. */
+  let exp =
+      (~target_id: option(Id.t), replacement: Exp.t, root: Exp.t)
+      : option((Exp.t, Exp.t)) =>
+    switch (target_id) {
+    | None => Some((root, replacement))
+    | Some(target_id) =>
+      replace(
+        ~map_term=(f_exp, e) => Exp.map_term(~f_exp, e),
+        ~rep_id=Exp.rep_id,
+        ~target_id,
+        replacement,
+        root,
+      )
+    };
+
+  /* For proofs nested in program syntax. */
+  let proof_in_exp =
+      (~target_id: Id.t, replacement: Proof.t, root: Exp.t)
+      : option((Proof.t, Exp.t)) =>
+    replace(
+      ~map_term=(f_proof, e) => Exp.map_term(~f_proof, e),
+      ~rep_id=Proof.rep_id,
+      ~target_id,
+      replacement,
+      root,
+    );
+
+  /* The `Seq` whose direct child is `target_id`, and its other child. */
+  let rec seq_parent =
+          (~target_id: Id.t, p: Proof.t): option((Id.t, Proof.t)) =>
+    switch (p.term) {
+    | Seq(p1, p2) when Id.equal(Proof.rep_id(p1), target_id) =>
+      Some((Proof.rep_id(p), p2))
+    | Seq(p1, p2) when Id.equal(Proof.rep_id(p2), target_id) =>
+      Some((Proof.rep_id(p), p1))
+    | _ => List.find_map(~f=seq_parent(~target_id), Proof.children(p))
+    };
+
+  /* For proofs nested in program syntax. */
+  let seq_parent_in_exp =
+      (~target_id: Id.t, root: Exp.t): option((Id.t, Proof.t)) => {
+    let result = ref(None);
+    let _: Exp.t =
+      Exp.map_term(
+        ~f_proof=
+          (_cont, p) => {
+            switch (result^) {
+            | None => result := seq_parent(~target_id, p)
+            | Some(_) => ()
+            };
+            p;
+          },
+        root,
+      );
+    result^;
+  };
+
+  /* The theorem whose proof has the node `proof_id`: its id and its whole
+   * proof. */
+  let theorem_around =
+      (~proof_id: Id.t, root: Exp.t): option((Id.t, Proof.t)) => {
+    let rec has_node = (p: Proof.t): bool =>
+      Id.equal(Proof.rep_id(p), proof_id)
+      || List.exists(~f=has_node, Proof.children(p));
+    let result = ref(None);
+    let _: Exp.t =
+      Exp.map_term(
+        ~f_exp=
+          (cont, e) => {
+            switch (e.term) {
+            | Theorem(_, _, proof, _)
+                when Option.is_none(result^) && has_node(proof) =>
+              result := Some((Exp.rep_id(e), proof))
+            | _ => ()
+            };
+            cont(e);
+          },
+        root,
+      );
+    result^;
+  };
+
+  /* Removing a step rewrites its enclosing `Seq` to the surviving sibling,
+   * so the step and its `;` leave the text together. A step that is the
+   * whole proof becomes a hole. Returns the id to replace and what
+   * replaces it. */
+  let step_removal =
+      (~target_id: Id.t, seq_parent: option((Id.t, Proof.t)))
+      : (Id.t, Proof.t) =>
+    switch (seq_parent) {
+    | Some(found) => found
+    | None => (target_id, Proof.fresh(EmptyHole))
+    };
+};
+
+/* Writing a replaced sub-term back into the program's segment.
+ *
+ * Re-serializing the whole program around a replaced sub-term reformats
+ * all of the user's code (secondary, lexemes, parens). So `local` instead
+ * finds the pieces the old sub-term came from in the current segment and
+ * replaces just that range, leaving text elsewhere exactly as it was.
+ * `whole_program` is the fallback. */
+module Splice = {
+  /* The editable writer: display settings (folded function bodies, hidden
+   * ascriptions) would destroy user code. It keeps literals as they were
+   * spelled (`007`). */
+  let to_segment = (a: Any.t): Segment.t =>
+    ExpToSegment.any_to_segment(
+      ~settings=ExpToSegment.Settings.editable(~inline=false),
+      a,
+    );
+
+  type outcome =
+    | NotFound /* extent not in this subtree */
+    | Spliced
+    | Failed; /* extent found but can't be spliced safely */
+
+  /* The range is found by id: term ids come from the pieces they were
+   * parsed from, and the serializer stamps term ids back onto the pieces
+   * it emits, so serializing the old sub-term yields the ids of the
+   * pieces it occupies (plus fresh secondary ids, which match nothing).
+   *
+   * With `reflow` the replacement is pretty-printed by itself.
+   *
+   * None when the range can't be found or the splice wouldn't reparse
+   * faithfully. */
+  let local =
+      (~old_node: Any.t, ~replacement: Any.t, ~reflow: bool, seg: Segment.t)
+      : option(Segment.t) => {
+    let old_ids =
+      old_node
+      |> to_segment
+      |> Segment.ids
+      |> List.map(~f=id => (id, ()))
+      |> Id.Map.of_list;
+    let raw = to_segment(replacement);
+    let raw_atomic =
+      List.length(List.filter(~f=p => !Piece.is_secondary(p), raw)) <= 1;
+    let is_match = (p: Piece.t) => Id.Map.mem(Piece.id(p), old_ids);
+    let rec go = (seg: Segment.t): (Segment.t, outcome) => {
+      let matched_idxs =
+        seg
+        |> List.mapi(~f=(i, p) => is_match(p) ? Some(i) : None)
+        |> List.filter_map(~f=Fn.id);
+      switch (matched_idxs) {
+      | [] => descend(seg)
+      | [first, ...rest] =>
+        let lo = first; /* mapi indices are ascending */
+        let hi = List.fold_left(~f=max, ~init=first, rest);
+        /* every non-secondary piece inside the range must belong to the
+         * old sub-term; a foreign tile wedged in means the id mapping is
+         * broken and splicing would eat unrelated syntax */
+        let range_ok =
+          seg
+          |> List.mapi(~f=(i, p) => (i, p))
+          |> List.for_all(~f=((i, p)) =>
+               i < lo || i > hi || is_match(p) || Piece.is_secondary(p)
+             );
+        if (!range_ok) {
+          (seg, Failed);
+        } else {
+          let pre = List.filteri(~f=(i, _) => i < lo, seg);
+          let post = List.filteri(~f=(i, _) => i > hi, seg);
+          /* If the old sub-term shares this level with sibling pieces
+           * (operators, other steps), a multi-piece replacement could
+           * re-associate on reparse. Expressions get a defensive Parens.
+           * Proofs fail here, and `apply_patch` replaces the theorem's
+           * whole proof instead, which has its slot to itself. */
+          let partial =
+            List.exists(~f=p => !Piece.is_secondary(p), pre @ post);
+          let new_seg =
+            if (!partial || raw_atomic) {
+              Some(raw);
+            } else {
+              switch (replacement) {
+              | Exp(e) => Some(to_segment(Exp(Exp.fresh(Parens(e)))))
+              | _ => None
+              };
+            };
+          switch (new_seg) {
+          | None => (seg, Failed)
+          | Some(new_seg) =>
+            let new_seg = reflow ? PrettySegment.prettify(new_seg) : new_seg;
+            (pre @ new_seg @ post, Spliced);
+          };
+        };
+      };
+    }
+    and descend = (seg: Segment.t): (Segment.t, outcome) => {
+      let (rev_pieces, outcome) =
+        List.fold_left(
+          ~f=
+            ((acc, outcome), p: Piece.t) =>
+              switch (outcome, p) {
+              | (NotFound, Tile(t)) =>
+                let (rev_children, outcome) =
+                  List.fold_left(
+                    ~f=
+                      ((cs, oc), child) =>
+                        switch (oc) {
+                        | NotFound =>
+                          let (child', oc') = go(child);
+                          ([child', ...cs], oc');
+                        | Spliced
+                        | Failed => ([child, ...cs], oc)
+                        },
+                    ~init=([], NotFound),
+                    t.children,
+                  );
+                let tile: Piece.t =
+                  Tile({
+                    ...t,
+                    children: List.rev(rev_children),
+                  });
+                ([tile, ...acc], outcome);
+              | _ => ([p, ...acc], outcome)
+              },
+          ~init=([], NotFound),
+          seg,
+        );
+      (List.rev(rev_pieces), outcome);
+    };
+    switch (go(seg)) {
+    | (seg', Spliced) => Some(seg')
+    | (_, NotFound | Failed) => None
+    };
+  };
+
+  /* Re-serialize the whole program. That discards its layout, so with
+   * `reflow` all of it is pretty-printed. */
+  let whole_program = (~reflow: bool, root: Exp.t): Segment.t => {
+    let seg = to_segment(Exp(root));
+    reflow ? PrettySegment.prettify(seg) : seg;
+  };
+};
+
+/* Laying out a theorem's proof again after an edit to it. */
+module Reflow = {
+  /* The proof is laid out as a whole and inside its theorem, because an
+   * edit to one step changes the lines around it: a second step turns a
+   * one-line proof into a block, and the block is indented from where the
+   * theorem sits. Only the slot of the proof is rewritten, so the
+   * statement and the program around the theorem keep their text, and
+   * `Keep.text` then puts back the proof's own text wherever the edit
+   * didn't change it. */
+  let proof = (~theorem_id: Id.t, seg: Segment.t): Segment.t => {
+    /* `f` gives the new contents of a slot of steps, from the theorem's
+     * tile and the slot's index in it. */
+    let map_steps = (f: (Tile.t, int) => Segment.t): (Segment.t => Segment.t) =>
+      Segment.map_deep(
+        List.map(~f=(p: Piece.t) =>
+          switch (p) {
+          | Tile(t) when Id.equal(t.id, theorem_id) =>
+            Piece.Tile({
+              ...t,
+              children:
+                List.mapi(
+                  ~f=
+                    (i, (sort, child)) =>
+                      Sort.equal(sort, Proof) ? f(t, i) : child,
+                  Tile.sorted_children(t),
+                ),
+            })
+          | _ => p
+          }
+        ),
+      );
+    let laid_out =
+      map_steps(
+        (t, i) =>
+          /* Spacing first: the spliced-in steps come from the serializer,
+           * which writes `| x:: t =>`, and the pretty printer keeps a
+           * rule's pattern as it finds it. */
+          switch (
+            [Piece.Tile(t)]
+            |> SpaceNormalize.go(~canonicalize=true)
+            |> PrettySegment.prettify
+          ) {
+          | [Tile(pretty)]
+              when List.length(pretty.children) == List.length(t.children) =>
+            List.nth_exn(pretty.children, i)
+          | _ => List.nth_exn(t.children, i)
+          },
+        seg,
+      );
+    let levels = Indentation.level_map(laid_out);
+    map_steps(
+      (t, i) =>
+        Indentation.fix_indentation_in_segment(
+          levels,
+          List.nth_exn(t.children, i),
+        ),
+      laid_out,
+    );
+  };
+};
+
+/* Putting the user's whitespace and comments back after an edit.
+ *
+ * The edit itself is made by printing terms, so the edited segment's
+ * tokens are right but its layout is the printer's. `text` keeps those
+ * tokens and gives each gap between two of them the text it had before
+ * the edit, when the tokens on either side of it are both still there.
+ * Only gaps next to new tokens take the printer's layout. So separators
+ * between surviving steps, comments and hand indentation all stay.
+ *
+ * Tokens are matched by id first: the printer stamps term ids onto the
+ * pieces it writes, so a carried-over sub-term's tokens keep theirs. A
+ * node the edit rebuilt has fresh ids, and its tokens are matched to the
+ * old ones by label between the id matches, so that rebuilding a form
+ * keeps the layout around its other children. */
+module Keep = {
+  /* A segment as its tokens (tile shards, grout, projectors), with the
+   * run of secondary before each one and one more for the run at the
+   * end. A gap's `owner` is the tile whose child it lies in, and its
+   * depth is how many tiles' children it lies in. */
+  type flat = {
+    tokens: array((Id.t, string)),
+    gaps: array(Segment.t),
+    owners: array(option(Id.t)),
+    depths: array(int),
+    /* For each tile child, the indices of its first gap and its last:
+     * the runs just inside its delimiters. */
+    children: list((int, int)),
+  };
+
+  let flatten = (seg: Segment.t): flat => {
+    let tokens = ref([]);
+    let gaps = ref([]);
+    let owners = ref([]);
+    let depths = ref([]);
+    let children = ref([]);
+    let run = ref([]);
+    let count = ref(0);
+    let token = (~owner, ~depth, tok) => {
+      gaps := [List.rev(run^), ...gaps^];
+      owners := [owner, ...owners^];
+      depths := [depth, ...depths^];
+      tokens := [tok, ...tokens^];
+      run := [];
+      count := count^ + 1;
+    };
+    let rec level = (~owner, ~depth, seg: Segment.t) =>
+      List.iter(
+        ~f=
+          (p: Piece.t) =>
+            switch (p) {
+            | Secondary(_) => run := [p, ...run^]
+            | Tile(t) =>
+              List.iteri(
+                ~f=
+                  (i, shard) => {
+                    if (i > 0) {
+                      let first = count^;
+                      level(
+                        ~owner=Some(t.id),
+                        ~depth=depth + 1,
+                        List.nth_exn(t.children, i - 1),
+                      );
+                      children := [(first, count^), ...children^];
+                    };
+                    let (owner, depth) =
+                      i == 0 ? (owner, depth) : (Some(t.id), depth + 1);
+                    token(~owner, ~depth, (t.id, Tile.token(t, shard)));
+                  },
+                t.shards,
+              )
+            | Grout(g) => token(~owner, ~depth, (g.id, ""))
+            | Projector(pr) => token(~owner, ~depth, (pr.id, ""))
+            },
+        seg,
+      );
+    level(~owner=None, ~depth=0, seg);
+    gaps := [List.rev(run^), ...gaps^];
+    owners := [None, ...owners^];
+    depths := [0, ...depths^];
+    {
+      tokens: Array.of_list(List.rev(tokens^)),
+      gaps: Array.of_list(List.rev(gaps^)),
+      owners: Array.of_list(List.rev(owners^)),
+      depths: Array.of_list(List.rev(depths^)),
+      children: children^,
+    };
+  };
+
+  /* Which old token each new token is, and back. Tokens with the same id
+   * and label are matched first, in order; between those, a longest
+   * common subsequence of labels matches the tokens of rebuilt nodes. */
+  let align =
+      (old: flat, new_: flat): (array(option(int)), array(option(int))) => {
+    let n_old = Array.length(old.tokens);
+    let n_new = Array.length(new_.tokens);
+    let to_new = Array.create(~len=n_old, None);
+    let to_old = Array.create(~len=n_new, None);
+    let pair = (i, j) => {
+      to_new[i] = Some(j);
+      to_old[j] = Some(i);
+    };
+    let old_index = Stdlib.Hashtbl.create(n_old);
+    Array.iteri(old.tokens, ~f=(i, tok) =>
+      Stdlib.Hashtbl.replace(old_index, tok, i)
+    );
+    let anchors =
+      Array.to_list(new_.tokens)
+      |> List.mapi(~f=(j, tok) =>
+           (j, Stdlib.Hashtbl.find_opt(old_index, tok))
+         )
+      |> List.fold_left(
+           ~f=
+             ((acc, last), (j, i)) =>
+               switch (i) {
+               | Some(i) when i > last => ([(i, j), ...acc], i)
+               | _ => (acc, last)
+               },
+           ~init=([], (-1)),
+         )
+      |> fst
+      |> List.rev;
+    /* Matches labels in old[i0, i1) against new[j0, j1). Stretches are
+     * the insides of rebuilt nodes, so they are short; a long one is
+     * left unmatched rather than paying for the table. Holes have no
+     * label: a hole the edit filled must not match one it wrote. */
+    let by_label = (i0, i1, j0, j1) => {
+      let (m, n) = (i1 - i0, j1 - j0);
+      if (m > 0 && n > 0 && m * n <= 250_000) {
+        let label_at = (flat, k) => snd(flat.tokens[k]);
+        let same = (i, j) =>
+          !String.is_empty(label_at(old, i0 + i))
+          && String.equal(label_at(old, i0 + i), label_at(new_, j0 + j));
+        let table = Array.make_matrix(~dimx=m + 1, ~dimy=n + 1, 0);
+        for (i in m - 1 downto 0) {
+          for (j in n - 1 downto 0) {
+            table[i][j] =
+              same(i, j)
+                ? table[i + 1][j + 1] + 1
+                : max(table[i + 1][j], table[i][j + 1]);
+          };
+        };
+        let rec walk = (i, j) =>
+          if (i < m && j < n) {
+            if (same(i, j)) {
+              pair(i0 + i, j0 + j);
+              walk(i + 1, j + 1);
+            } else if (table[i + 1][j] >= table[i][j + 1]) {
+              walk(i + 1, j);
+            } else {
+              walk(i, j + 1);
+            };
+          };
+        walk(0, 0);
+      };
+    };
+    let last =
+      List.fold_left(
+        ~f=
+          ((i0, j0), (i, j)) => {
+            by_label(i0, i, j0, j);
+            pair(i, j);
+            (i + 1, j + 1);
+          },
+        ~init=(0, 0),
+        anchors,
+      );
+    by_label(fst(last), n_old, snd(last), n_new);
+    (to_new, to_old);
+  };
+
+  let is_comment = (p: Piece.t) =>
+    Piece.is_secondary(p) && !Piece.is_whitespace(p);
+
+  /* A gap's pieces up to its last comment, or nothing if it has none. */
+  let through_last_comment = (gap: Segment.t): Segment.t => {
+    let rec drop = (rev: Segment.t) =>
+      switch (rev) {
+      | [p, ...rest] when !is_comment(p) => drop(rest)
+      | _ => rev
+      };
+    gap |> List.rev |> drop |> List.rev;
+  };
+
+  /* `after`, an edit of `before`, with `before`'s layout wherever the
+   * edit left it alone. */
+  let text = (~before: Segment.t, ~after: Segment.t): Segment.t => {
+    let old = flatten(before);
+    let new_ = flatten(after);
+    let (to_new, to_old) = align(old, new_);
+    let (n_old, n_new) = (
+      Array.length(old.tokens),
+      Array.length(new_.tokens),
+    );
+    /* Indices -1 and n stand for the start and end of the program. */
+    let old_of = j =>
+      j < 0 ? Some(-1) : j >= n_new ? Some(n_old) : to_old[j];
+    let new_of = i =>
+      i < 0 ? Some(-1) : i >= n_old ? Some(n_new) : to_new[i];
+    /* Tiles with a token in `after`, under their old ids. */
+    let kept_tiles = Stdlib.Hashtbl.create(n_old);
+    Array.iteri(to_new, ~f=(i, j) =>
+      if (Option.is_some(j)) {
+        Stdlib.Hashtbl.replace(kept_tiles, fst(old.tokens[i]), ());
+      }
+    );
+    let survives = (owner: option(Id.t)) =>
+      switch (owner) {
+      | None => true
+      | Some(id) => Stdlib.Hashtbl.mem(kept_tiles, id)
+      };
+    /* Gap j was a gap of `before` too: the tokens around it were next to
+     * each other there. */
+    let unchanged = j =>
+      switch (old_of(j - 1), old_of(j)) {
+      | (Some(x), Some(y)) => y == x + 1
+      | _ => false
+      };
+    /* The gaps just inside a child whose contents changed: when such a
+     * child becomes a block, its first and last lines move. */
+    let at_changed_edge = Array.create(~len=n_new + 1, false);
+    List.iter(
+      ~f=
+        ((first, last)) =>
+          if (!
+                List.for_all(
+                  ~f=unchanged,
+                  List.init(last - first + 1, ~f=k => first + k),
+                )) {
+            at_changed_edge[first] = true;
+            at_changed_edge[last] = true;
+          },
+      new_.children,
+    );
+    /* The old gap before each old token stays before it, unless the token
+     * that preceded it there now comes after it. When new tokens went in
+     * between those two, the gap goes where they are shallowest, latest
+     * among equals: before a step inserted ahead of the token, but outside
+     * parens opened around it. A comment that ended the earlier token's
+     * line stays on that line, ahead of the first new line break. */
+    let old_gap_at = Array.create(~len=n_new + 1, None);
+    let line_ends = Array.create(~len=n_new + 1, []);
+    for (j in 0 to n_new) {
+      switch (old_of(j)) {
+      | Some(y) =>
+        let gap = old.gaps[y];
+        switch (new_of(y - 1)) {
+        | Some(x) when x >= j => ()
+        | Some(x) when x < j - 1 =>
+          let target =
+            List.init(j - x - 1, ~f=k => x + 2 + k)
+            |> List.fold_left(
+                 ~f=
+                   (best, k) =>
+                     new_.depths[k] <= new_.depths[best] ? k : best,
+                 ~init=x + 1,
+               );
+          let (line_end, lb, rest) = ListUtil.split(gap, Piece.is_linebreak);
+          let first_break =
+            List.init(target - x - 1, ~f=k => x + 1 + k)
+            |> List.find(~f=k =>
+                 List.exists(~f=Piece.is_linebreak, new_.gaps[k])
+               );
+          switch (lb, first_break) {
+          | (Some(lb), Some(k)) when List.exists(~f=is_comment, line_end) =>
+            line_ends[k] = line_end;
+            old_gap_at[target] = Some([lb, ...rest]);
+          | _ => old_gap_at[target] = Some(gap)
+          };
+        | _ => old_gap_at[j] = Some(gap)
+        };
+      | None => ()
+      };
+    };
+    /* The comments of the old gaps `is`, unless they were inside a
+     * deleted node. */
+    let comments_of = (is: list(int)): Segment.t =>
+      is
+      |> List.filter(~f=i => survives(old.owners[i]))
+      |> List.concat_map(~f=i => old.gaps[i])
+      |> through_last_comment;
+    let breaks = (gap: Segment.t) =>
+      List.length(List.filter(~f=Piece.is_linebreak, gap));
+    /* The edited segment can hold old trivia where the edit didn't reach.
+     * Placing that is up to the rules here, so a printed gap loses its old
+     * comments, each with the whitespace before it, and gives the rest of
+     * its old whitespace under fresh ids. */
+    let old_trivia = Stdlib.Hashtbl.create(64);
+    Array.iter(
+      ~f=
+        List.iter(~f=p =>
+          Stdlib.Hashtbl.replace(old_trivia, Piece.id(p), ())
+        ),
+      old.gaps,
+    );
+    let printed = j =>
+      List.fold_left(
+        ~f=
+          (acc: Segment.t, p: Piece.t) =>
+            switch (p) {
+            | Secondary(s) when Stdlib.Hashtbl.mem(old_trivia, s.id) =>
+              if (is_comment(p)) {
+                let rec drop_whitespace = (rev: Segment.t) =>
+                  switch (rev) {
+                  | [q, ...rest] when Piece.is_whitespace(q) =>
+                    drop_whitespace(rest)
+                  | _ => rev
+                  };
+                drop_whitespace(acc);
+              } else {
+                [
+                  Piece.Secondary({
+                    ...s,
+                    id: Id.mk(),
+                  }),
+                  ...acc,
+                ];
+              }
+            | _ => [p, ...acc]
+            },
+        ~init=[],
+        new_.gaps[j],
+      )
+      |> List.rev;
+    let gap = j => {
+      let printed = printed(j);
+      /* The tokens deleted right after the token at j - 1. */
+      let deleted =
+        switch (old_of(j - 1)) {
+        | Some(x) =>
+          let rec from = i =>
+            i < n_old && Option.is_none(new_of(i))
+              ? [i, ...from(i + 1)] : [];
+          from(x + 1);
+        | None => []
+        };
+      let kept = Option.value(~default=printed, old_gap_at[j]);
+      /* Text replaced by new tokens leaves its first gap before them. A
+       * deletion between two surviving tokens leaves one of the gaps
+       * around it: the one with more line breaks, so that the lines on
+       * either side of a deleted step stay where they were. */
+      let (before, base, after) =
+        switch (deleted) {
+        | [first, ...inside] when Option.is_none(old_of(j)) => (
+            [],
+            old.gaps[first],
+            comments_of(inside),
+          )
+        | [first, ...inside]
+            when
+              Option.equal(
+                Int.equal,
+                old_of(j),
+                Some(first + List.length(deleted)),
+              )
+              && breaks(old.gaps[first]) > breaks(kept) => (
+            [],
+            old.gaps[first],
+            comments_of(inside) @ through_last_comment(kept),
+          )
+        | _ => (comments_of(deleted), kept, [])
+        };
+      let base =
+        switch (base) {
+        /* Two tokens that were never next to each other could fuse. */
+        | [] when !List.is_empty(printed) && !unchanged(j) => printed
+        /* A block whose contents changed takes the new line breaks at its
+         * edges, as a one-line proof does when it gets a second step. */
+        | _
+            when
+              at_changed_edge[j] && breaks(base) == 0 && breaks(printed) > 0 =>
+          through_last_comment(base) @ snd(Segment.split_space_run(printed))
+        | _ => base
+        };
+      let before = line_ends[j] @ before;
+      let space = Indentation.make_indent_spaces(1);
+      let before =
+        switch (before, base) {
+        | ([], _) => []
+        | (_, [p, ..._]) when Piece.is_whitespace(p) => before
+        | _ => before @ space
+        };
+      before @ base @ (List.is_empty(after) ? [] : after @ space);
+    };
+    let gaps = Array.init(n_new + 1, ~f=gap);
+    let next = ref(0);
+    let take_gap = () => gaps[next^];
+    let rec level = (seg: Segment.t): Segment.t => {
+      let pieces =
+        seg
+        |> List.filter(~f=p => !Piece.is_secondary(p))
+        |> List.concat_map(~f=p => {
+             let g = take_gap();
+             g @ [piece(p)];
+           });
+      pieces @ take_gap();
+    }
+    and piece = (p: Piece.t): Piece.t =>
+      switch (p) {
+      | Tile(t) =>
+        incr(next);
+        let children =
+          List.map(
+            ~f=
+              child => {
+                let child = level(child);
+                incr(next);
+                child;
+              },
+            t.children,
+          );
+        Tile({
+          ...t,
+          children,
+        });
+      | Grout(_)
+      | Secondary(_)
+      | Projector(_) =>
+        incr(next);
+        p;
+      };
+    let merged = level(after);
+    /* An old line keeps its indentation, moved by as much as its depth in
+     * the program changed; a new one gets the indentation of its depth. */
+    let old_levels = Indentation.level_map(before);
+    let new_levels = Indentation.level_map(merged);
+    let reindent = (seg: Segment.t): Segment.t => {
+      let rec go = (seg: Segment.t) =>
+        switch (seg) {
+        | [lb, ...rest] when Piece.is_linebreak(lb) =>
+          let (spaces, rest) = Segment.split_space_run(rest);
+          let id = Piece.id(lb);
+          let width =
+            switch (
+              Id.Map.find_opt(id, old_levels),
+              Id.Map.find_opt(id, new_levels),
+            ) {
+            | (Some(was), Some(is)) =>
+              max(0, List.length(spaces) + is - was)
+            | (None, Some(is)) => is
+            | (_, None) => List.length(spaces)
+            };
+          let spaces =
+            List.length(spaces) == width
+              ? spaces : Indentation.make_indent_spaces(width);
+          [lb, ...spaces] @ go(rest);
+        | [p, ...rest] => [p, ...go(rest)]
+        | [] => []
+        };
+      go(seg);
+    };
+    Segment.map_deep(reindent, merged);
+  };
+};
+
+let apply_patch = (zipper: Zipper.t, patch: patch): Zipper.t => {
+  let root = MakeTerm.from_zip_for_sem(zipper, ~root=Exp).term;
+  /* A proof's replacement is written in as it is serialized, and with
+   * `reflow` the theorem's whole proof is then laid out. Either way,
+   * `Keep.text` gives the result back the user's text wherever the edit
+   * didn't change it. */
+  let replace_proof = (~reflow, ~target_id, replacement) =>
+    switch (Rewrite.proof_in_exp(~target_id, replacement, root)) {
+    | Some((old, new_root)) =>
+      let theorem =
+        Rewrite.theorem_around(
+          ~proof_id=Proof.rep_id(replacement),
+          new_root,
+        );
+      /* A replacement of several pieces can't be spliced in beside the
+       * old node's siblings, but its theorem's whole proof can take the
+       * place of the old one. */
+      let whole_proofs =
+        switch (Rewrite.theorem_around(~proof_id=target_id, root), theorem) {
+        | (Some((_, before)), Some((_, after))) => [(before, after)]
+        | _ => []
+        };
+      CaretPreserving.transform(
+        zipper,
+        seg => {
+          let spliced =
+            List.find_map(
+              ~f=
+                ((before, after)) =>
+                  Splice.local(
+                    ~old_node=Proof(before),
+                    ~replacement=Proof(after),
+                    ~reflow=false,
+                    seg,
+                  ),
+              [(old, replacement), ...whole_proofs],
+            );
+          let edited =
+            switch (spliced) {
+            | Some(edited) => edited
+            | None => Splice.whole_program(~reflow, new_root)
+            };
+          let edited =
+            switch (theorem) {
+            | Some((theorem_id, _)) when reflow =>
+              Reflow.proof(~theorem_id, edited)
+            | _ => edited
+            };
+          Keep.text(~before=seg, ~after=edited);
+        },
+      );
+    | None => zipper
+    };
+  switch (patch) {
+  | ExpPatch({target_id, replacement, reflow}) =>
+    switch (Rewrite.exp(~target_id, replacement, root)) {
+    | Some((old, new_root)) =>
+      CaretPreserving.transform(
+        zipper,
+        seg => {
+          let edited =
+            switch (
+              Splice.local(
+                ~old_node=Exp(old),
+                ~replacement=Exp(replacement),
+                ~reflow,
+                seg,
+              )
+            ) {
+            | Some(edited) => edited
+            | None => Splice.whole_program(~reflow, new_root)
+            };
+          Keep.text(~before=seg, ~after=edited);
+        },
+      )
+    | None => zipper
+    }
+  | ProofPatch({target_id, replacement, reflow}) =>
+    replace_proof(~reflow, ~target_id, replacement)
+  | ProofRemovePatch({target_id}) =>
+    let (target_id, replacement) =
+      Rewrite.step_removal(
+        ~target_id,
+        Rewrite.seq_parent_in_exp(~target_id, root),
+      );
+    replace_proof(~reflow=true, ~target_id, replacement);
+  };
+};
```

</details>

<details>
<summary><code>test/Test_EditorTransform.re</code> · Patch tests: rewrites, step removal, reflow and kept comments.</summary>

<!-- changetour:hunk file="test/Test_EditorTransform.re" summary="Patch tests: rewrites, step removal, reflow and kept comments." baseBlob="469e31baa40aa06b38aa0d551827b818fe384615" -->

```diff
@@ -0,0 +1,751 @@
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+
+let parse_zipper = (s: string): Haz3lcore.Zipper.t =>
+  switch (Haz3lcore.Parser.to_zipper(s, ~root=Exp)) {
+  | Some(zipper) => zipper
+  | None => Alcotest.fail("Failed to parse zipper: " ++ s)
+  };
+
+let zipper_term = (zipper: Haz3lcore.Zipper.t): Exp.t =>
+  Haz3lcore.MakeTerm.from_zip_for_sem(zipper, ~root=Exp).term;
+
+/* Find the first Theorem's proof sub-term in an expression. */
+let find_theorem_proof = (e: Exp.t): option(Proof.t) => {
+  let found = ref(None);
+  let f_exp = (continue, e: Exp.t): Exp.t =>
+    switch (e.term) {
+    | Theorem(_, _, proof, _) when Option.is_none(found^) =>
+      found := Some(proof);
+      e;
+    | _ => continue(e)
+    };
+  let _ = TermBase.Exp.map_term(~f_exp, e);
+  found^;
+};
+
+let theorem_proof = (src: string): Proof.t =>
+  switch (find_theorem_proof(parse_exp(src))) {
+  | Some(p) => p
+  | None => Alcotest.fail("no theorem proof in: " ++ src)
+  };
+
+/* Find all theorem proofs, in traversal order (for multi-theorem programs). */
+let find_theorem_proofs = (e: Exp.t): list(Proof.t) => {
+  let found = ref([]);
+  let f_exp = (continue, e: Exp.t): Exp.t =>
+    switch (e.term) {
+    | Theorem(_, _, proof, _) =>
+      found := found^ @ [proof];
+      continue(e);
+    | _ => continue(e)
+    };
+  let _ = TermBase.Exp.map_term(~f_exp, e);
+  found^;
+};
+
+/* Collect proof sub-nodes satisfying `pred`, in traversal order. */
+let rec find_proofs = (pred: Proof.t => bool, p: Proof.t): list(Proof.t) =>
+  (pred(p) ? [p] : [])
+  @ List.concat_map(~f=find_proofs(pred), Proof.children(p));
+
+let is_eval_step = (p: Proof.t): bool =>
+  switch (p.term) {
+  | EvalStep => true
+  | _ => false
+  };
+
+let is_focus_step = (p: Proof.t): bool =>
+  switch (p.term) {
+  | Focus(_) => true
+  | _ => false
+  };
+
+/* Every tile id in the zipper's segment, children included. A tile id
+   appearing twice is the shard-mismatch crash in latent form. */
+let rec tile_ids = (seg: Haz3lcore.Segment.t): list(Id.t) =>
+  List.concat_map(
+    ~f=
+      (p: Haz3lcore.Piece.t) =>
+        switch (p) {
+        | Tile(t) => [
+            Haz3lcore.Piece.id(p),
+            ...tile_ids(List.concat(t.children)),
+          ]
+        | Grout(_)
+        | Secondary(_)
+        | Projector(_) => []
+        },
+    seg,
+  );
+
+let duplicate_tile_ids = (z: Haz3lcore.Zipper.t): list(Id.t) => {
+  let seen = Stdlib.Hashtbl.create(64);
+  List.filter(
+    ~f=
+      id =>
+        switch (Stdlib.Hashtbl.find_opt(seen, id)) {
+        | Some () => true
+        | None =>
+          Stdlib.Hashtbl.add(seen, id, ());
+          false;
+        },
+    tile_ids(Haz3lcore.Zipper.unselect_and_zip(z)),
+  );
+};
+
+let check_no_duplicate_tile_ids = (~msg: string, z: Haz3lcore.Zipper.t) => {
+  let dups = duplicate_tile_ids(z);
+  check(
+    int,
+    msg
+    ++ " — duplicated tile ids: "
+    ++ String.concat(~sep=", ", List.map(~f=Id.to_string, dups))
+    ++ "\nin:\n"
+    ++ Haz3lcore.Printer.of_zipper(~holes="?", z),
+    0,
+    List.length(dups),
+  );
+};
+
+let serialize = (z: Haz3lcore.Zipper.t): string =>
+  Haz3lcore.Printer.of_zipper(~holes="?", z);
+
+let count_newlines = (s: string): int =>
+  String.fold(s, ~init=0, ~f=(n, c) => Char.equal(c, '\n') ? n + 1 : n);
+
+let contains_substring = (haystack: string, needle: string): bool => {
+  let hl = String.length(haystack);
+  let nl = String.length(needle);
+  let rec go = i =>
+    i
+    + nl <= hl
+    && (
+      String.equal(String.sub(haystack, ~pos=i, ~len=nl), needle)
+      || go(i + 1)
+    );
+  nl == 0 || go(0);
+};
+
+let check_contains = (~msg: string, haystack: string, needle: string) =>
+  check(
+    bool,
+    msg ++ " — expected to find:\n" ++ needle ++ "\nin:\n" ++ haystack,
+    true,
+    contains_substring(haystack, needle),
+  );
+
+/* Apply a proof patch to the proof selected by `select` (out of all proof
+   sub-nodes of all theorems), returning the patched zipper. */
+let patch_proof_zipper =
+    (
+      ~reflow=true,
+      ~select: Exp.t => option(Proof.t)=find_theorem_proof,
+      z: Haz3lcore.Zipper.t,
+      replacement: Proof.t,
+    )
+    : Haz3lcore.Zipper.t => {
+  /* target_id must come from the same zipper `z` (ids are per-parse). */
+  let target_id =
+    switch (select(zipper_term(z))) {
+    | Some(p) => Proof.rep_id(p)
+    | None => Alcotest.fail("proof selector found no target")
+    };
+  Haz3lcore.EditorTransform.apply_patch(
+    z,
+    Haz3lcore.EditorTransform.mk_proof_patch(
+      ~target_id,
+      ~reflow,
+      replacement,
+    ),
+  );
+};
+
+/* Apply a proof patch that replaces the (hole) proof of `target_src` with the
+   proof parsed from `replacement_src`, and return the serialized result. */
+let patch_proof = (~reflow=true, target_src: string, replacement_src: string) => {
+  let z = parse_zipper(target_src);
+  let replacement = theorem_proof(replacement_src);
+  patch_proof_zipper(~reflow, z, replacement) |> serialize;
+};
+
+let tests = (
+  "EditorTransform",
+  [
+    test_case(
+      "root transform rewrites the root expression",
+      `Quick,
+      () => {
+        let zipper = parse_zipper("1 + 2");
+        let transformed =
+          Haz3lcore.EditorTransform.apply_patch(
+            zipper,
+            Haz3lcore.EditorTransform.mk_patch(
+              ~reflow=false,
+              parse_exp("3 * 4"),
+            ),
+          );
+        check(
+          dhexp_typ,
+          "root rewrite should replace expression",
+          parse_exp("3 * 4"),
+          zipper_term(transformed),
+        );
+      },
+    ),
+    test_case(
+      "targeted transform rewrites only matching id",
+      `Quick,
+      () => {
+        let zipper = parse_zipper("(2 + 3) + 4");
+        let root_exp = zipper_term(zipper);
+        let target_id =
+          switch (Occurrence.nth(parse_exp("2 + 3"), 0, root_exp)) {
+          | Some(exp) => Exp.rep_id(exp)
+          | None => Alcotest.fail("Could not find target exp id")
+          };
+        let transformed =
+          Haz3lcore.EditorTransform.apply_patch(
+            zipper,
+            Haz3lcore.EditorTransform.mk_patch(
+              ~target_id,
+              ~reflow=false,
+              parse_exp("10"),
+            ),
+          );
+        check(
+          dhexp_typ,
+          "only selected sub-expression changes",
+          parse_exp("10 + 4"),
+          zipper_term(transformed),
+        );
+      },
+    ),
+    test_case(
+      "missing target id is a no-op",
+      `Quick,
+      () => {
+        let zipper = parse_zipper("1 + 2");
+        let original = zipper_term(zipper);
+        let transformed =
+          Haz3lcore.EditorTransform.apply_patch(
+            zipper,
+            Haz3lcore.EditorTransform.mk_patch(
+              ~target_id=Id.mk(),
+              ~reflow=false,
+              parse_exp("0"),
+            ),
+          );
+        check(
+          dhexp_typ,
+          "missing id leaves expression unchanged",
+          original,
+          zipper_term(transformed),
+        );
+      },
+    ),
+    test_case(
+      "apply_patch keeps zipper semantically valid",
+      `Quick,
+      () => {
+        let zipper = parse_zipper("1 + 2");
+        let target_id = None;
+        let transformed =
+          Haz3lcore.EditorTransform.apply_patch(
+            zipper,
+            Haz3lcore.EditorTransform.mk_patch(
+              ~target_id?,
+              parse_exp("let x = 1 in x"),
+            ),
+          );
+        let term = zipper_term(transformed);
+        check(
+          dhexp_typ,
+          "patched zipper should still produce a term",
+          parse_exp("let x = 1 in x"),
+          term,
+        );
+      },
+    ),
+    test_case(
+      "proof patch reflows multi-step proof onto separate lines",
+      `Quick,
+      () => {
+        let target = "theorem t = 1 + 1 + 1 == 2 proof ? in t";
+        let two_step = "theorem u = 1 == 1 proof from 1 do step end; from 1 do step end in u";
+        let reflowed = patch_proof(target, two_step);
+        let flat = patch_proof(~reflow=false, target, two_step);
+        check(
+          bool,
+          "reflow=true introduces more linebreaks than reflow=false",
+          true,
+          count_newlines(reflowed) > count_newlines(flat),
+        );
+      },
+    ),
+    test_case(
+      "proof patch reflows induction cases onto separate lines",
+      `Quick,
+      () => {
+        let target = "theorem t = 1 == 1 proof ? in t";
+        let induction = "theorem u = 1 == 1 proof induction y | a => from y do rewrite y end end | b => from z do rewrite z end end end in u";
+        let reflowed = patch_proof(target, induction);
+        let flat = patch_proof(~reflow=false, target, induction);
+        check(
+          bool,
+          "reflow=true introduces more linebreaks than reflow=false",
+          true,
+          count_newlines(reflowed) > count_newlines(flat),
+        );
+      },
+    ),
+    /* ---- Locality: a patch must not rewrite text outside its extent ---- */
+    test_case(
+      "proof patch preserves theorem statement byte-for-byte",
+      `Quick,
+      () => {
+        /* Extra parens and non-canonical spacing in the statement, which
+           the whole-program writer would normalize. */
+        let statement = "forall x:(([Int])) ->  x  ==  x";
+        let target = "theorem t = " ++ statement ++ " proof ? in t";
+        let out =
+          patch_proof(
+            target,
+            "theorem u = 1 == 1 proof from 1 do step end; from 1 do step end in u",
+          );
+        check_contains(~msg="statement survives untouched", out, statement);
+      },
+    ),
+    test_case(
+      "proof patch preserves comments elsewhere in the program",
+      `Quick,
+      () => {
+        let target = "#keep me exactly#\ntheorem t = 1 == 1 proof ? in t";
+        let out =
+          patch_proof(
+            target,
+            "theorem u = 1 == 1 proof from 1 do step end in u",
+          );
+        check_contains(~msg="comment survives", out, "#keep me exactly#");
+      },
+    ),
+    test_case(
+      "proof patch preserves literal lexemes elsewhere",
+      `Quick,
+      () => {
+        /* The term records `007`'s spelling, but only as a lexeme the
+           printer may drop; the patch must not. */
+        let target = "let k = 007 in theorem t = 1 == 1 proof ? in k";
+        let out =
+          patch_proof(
+            target,
+            "theorem u = 1 == 1 proof from 1 do step end in u",
+          );
+        check_contains(
+          ~msg="literal spelling survives",
+          out,
+          "let k = 007 in",
+        );
+      },
+    ),
+    test_case(
+      "proof patch preserves multi-line formatting of earlier bindings",
+      `Quick,
+      () => {
+        let binding = "let f = fun x ->\n  x + 1\nin";
+        let target = binding ++ "\ntheorem t = 1 == 1 proof ? in f(1)";
+        let out =
+          patch_proof(
+            target,
+            "theorem u = 1 == 1 proof from 1 do step end in u",
+          );
+        check_contains(~msg="binding layout survives", out, binding);
+      },
+    ),
+    test_case(
+      "patching one theorem leaves a sibling theorem untouched",
+      `Quick,
+      () => {
+        let first = "theorem a = 1  ==  1 proof ? in";
+        let target = first ++ "\ntheorem t = 2 == 2 proof ? in t";
+        let z = parse_zipper(target);
+        let select = (e: Exp.t) =>
+          switch (find_theorem_proofs(e)) {
+          | [_, second, ..._] => Some(second)
+          | _ => None
+          };
+        let replacement =
+          theorem_proof("theorem u = 1 == 1 proof from 1 do step end in u");
+        let out = patch_proof_zipper(~select, z, replacement) |> serialize;
+        check_contains(~msg="first theorem survives", out, first);
+        check_contains(~msg="patch landed", out, "from 1 do step end");
+      },
+    ),
+    /* ---- Stability: repeated patching must not accumulate anything ---- */
+    test_case(
+      "re-applying an equivalent proof patch is text-stable",
+      `Quick,
+      () => {
+        let target = "theorem t = forall x:[Int] -> x == x proof ? in t";
+        let replacement_src = "theorem u = 1 == 1 proof from 1 do step end; from 1 do step end in u";
+        let z1 =
+          patch_proof_zipper(
+            parse_zipper(target),
+            theorem_proof(replacement_src),
+          );
+        let once = serialize(z1);
+        /* Patch the result again with a fresh parse of the same proof. */
+        let z2 = patch_proof_zipper(z1, theorem_proof(replacement_src));
+        check(string, "second patch is a fixed point", once, serialize(z2));
+      },
+    ),
+    test_case(
+      "adding then removing an induction case leaves the statement alone",
+      `Quick,
+      () => {
+        /* Re-serializing the whole program on each case add/remove would
+           grow parens on the forall's ascription. */
+        let statement = "forall x:[Int] -> x == x";
+        let one_case =
+          "theorem t = "
+          ++ statement
+          ++ " proof induction y | a => from y do rewrite y end end end in t";
+        let two_case =
+          "theorem t = "
+          ++ statement
+          ++ " proof induction y | a => from y do rewrite y end end | b => from z do rewrite z end end end in t";
+        let z = parse_zipper(one_case);
+        let z = patch_proof_zipper(z, theorem_proof(two_case));
+        check_contains(
+          ~msg="statement intact after adding a case",
+          serialize(z),
+          statement,
+        );
+        let z = patch_proof_zipper(z, theorem_proof(one_case));
+        check_contains(
+          ~msg="statement intact after removing the case",
+          serialize(z),
+          statement,
+        );
+        /* And a second add/remove cycle lands on exactly the same text. */
+        let text_after_one_cycle = serialize(z);
+        let z = patch_proof_zipper(z, theorem_proof(two_case));
+        let z = patch_proof_zipper(z, theorem_proof(one_case));
+        check(
+          string,
+          "add/remove cycle is a fixed point",
+          text_after_one_cycle,
+          serialize(z),
+        );
+      },
+    ),
+    /* ---- Reparse safety: splices must preserve term structure ---- */
+    test_case(
+      "exp patch into operator context keeps precedence",
+      `Quick,
+      () => {
+        let z = parse_zipper("2 * 3");
+        let target_id =
+          switch (Occurrence.nth(parse_exp("3"), 0, zipper_term(z))) {
+          | Some(exp) => Exp.rep_id(exp)
+          | None => Alcotest.fail("Could not find target exp id")
+          };
+        let transformed =
+          Haz3lcore.EditorTransform.apply_patch(
+            z,
+            Haz3lcore.EditorTransform.mk_patch(
+              ~target_id,
+              parse_exp("5 + 6"),
+            ),
+          );
+        check(
+          dhexp_typ,
+          "splice must not re-associate as (2 * 5) + 6",
+          parse_exp("2 * (5 + 6)"),
+          zipper_term(transformed),
+        );
+      },
+    ),
+    test_case(
+      "atomic exp patch splices without disturbing surroundings",
+      `Quick,
+      () => {
+        let z = parse_zipper("2 * 3");
+        let target_id =
+          switch (Occurrence.nth(parse_exp("3"), 0, zipper_term(z))) {
+          | Some(exp) => Exp.rep_id(exp)
+          | None => Alcotest.fail("Could not find target exp id")
+          };
+        let out =
+          Haz3lcore.EditorTransform.apply_patch(
+            z,
+            Haz3lcore.EditorTransform.mk_patch(~target_id, parse_exp("7")),
+          )
+          |> serialize;
+        check(string, "only the operand changes", "2 * 7", out);
+      },
+    ),
+    test_case(
+      "multi-step proof replacing one step of a seq keeps all steps",
+      `Quick,
+      () => {
+        /* A multi-piece proof can't be spliced in beside the step's
+           siblings, so the theorem's whole proof is replaced; the steps
+           must still all be there. */
+        let target = "theorem t = 1 == 1 proof from y do rewrite y end end; from z do rewrite z end end in t";
+        let z = parse_zipper(target);
+        let select = (e: Exp.t) =>
+          switch (find_theorem_proof(e)) {
+          | Some(p) =>
+            switch (find_proofs(is_focus_step, p)) {
+            | [first, ..._] => Some(first)
+            | [] => None
+            }
+          | None => None
+          };
+        let replacement =
+          theorem_proof(
+            "theorem u = 1 == 1 proof from 1 do step end; from 2 do step end in u",
+          );
+        let out = patch_proof_zipper(~select, z, replacement);
+        let expected = "theorem t = 1 == 1 proof from 1 do step end; from 2 do step end; from z do rewrite z end end in t";
+        check(
+          dhexp_typ,
+          "all three steps present in order",
+          parse_exp(expected),
+          zipper_term(out),
+        );
+      },
+    ),
+    test_case(
+      "patching a case body keeps the statement and the other case",
+      `Quick,
+      () => {
+        let statement = "1  ==  1";
+        let target =
+          "theorem t = "
+          ++ statement
+          ++ " proof induction y | a => from y do rewrite y end end | b => from z do rewrite z end end end in t";
+        let z = parse_zipper(target);
+        let select = (e: Exp.t) =>
+          switch (find_theorem_proof(e)) {
+          | Some(p) =>
+            switch (find_proofs(is_focus_step, p)) {
+            | [first, ..._] => Some(first)
+            | [] => None
+            }
+          | None => None
+          };
+        let replacement =
+          theorem_proof("theorem u = 1 == 1 proof from 9 do step end in u");
+        let out = patch_proof_zipper(~select, z, replacement);
+        let text = serialize(out);
+        check_contains(~msg="statement intact", text, statement);
+        check_contains(
+          ~msg="patched case body landed",
+          text,
+          "from 9 do step end",
+        );
+        /* The untouched case is still present with its tokens intact. */
+        check_contains(
+          ~msg="sibling case intact",
+          text,
+          "from z do rewrite z end end",
+        );
+      },
+    ),
+    test_case(
+      "patched output reparses to the patched term",
+      `Quick,
+      () => {
+        let target = "theorem t = forall x:[Int] -> x == x proof ? in t";
+        let replacement_src = "theorem u = 1 == 1 proof induction y | a => from y do rewrite y end end | b => from z do rewrite z end end end in u";
+        let z =
+          patch_proof_zipper(
+            parse_zipper(target),
+            theorem_proof(replacement_src),
+          );
+        /* Serialize and reparse: the text must parse and mean the same. */
+        let reparsed = parse_zipper(serialize(z));
+        check(
+          dhexp_typ,
+          "text roundtrips through reparse",
+          zipper_term(z),
+          zipper_term(reparsed),
+        );
+      },
+    ),
+    test_case(
+      "missing target id leaves the program text untouched",
+      `Quick,
+      () => {
+        /* Non-canonical formatting everywhere: a no-op patch must not
+           reformat anything. */
+        let target = "let k = 007 in\ntheorem t = 1  ==  1 proof ? in k";
+        let z = parse_zipper(target);
+        let before = serialize(z);
+        let out =
+          Haz3lcore.EditorTransform.apply_patch(
+            z,
+            Haz3lcore.EditorTransform.mk_proof_patch(
+              ~target_id=Id.mk(),
+              theorem_proof(
+                "theorem u = 1 == 1 proof from 1 do step end in u",
+              ),
+            ),
+          );
+        check(string, "no-op patch changes nothing", before, serialize(out));
+      },
+    ),
+    test_case(
+      "extending an eval-step chain splices the second step",
+      `Quick,
+      () => {
+        /* Mirrors the stepper UI's ExtendProof patch: taking a second
+           step replaces the previous step's leaf with Seq(leaf, new). */
+        let target = "theorem thm = 1 + 4 == 5 proof \nfrom 1 + 4 do step end\n  in";
+        let z = parse_zipper(target);
+        let prev =
+          switch (find_theorem_proof(zipper_term(z))) {
+          | Some(p) =>
+            switch (find_proofs(is_focus_step, p)) {
+            | [step, ..._] => step
+            | [] => Alcotest.fail("no focus step found")
+            }
+          | None => Alcotest.fail("no theorem proof")
+          };
+        let head =
+          theorem_proof(
+            "theorem u = 1 == 1 proof from 5 == 5 do step end in u",
+          );
+        let replacement = Proof.fresh(Seq(prev, head));
+        let out =
+          Haz3lcore.EditorTransform.apply_patch(
+            z,
+            Haz3lcore.EditorTransform.mk_proof_patch(
+              ~target_id=Proof.rep_id(prev),
+              replacement,
+            ),
+          );
+        /* The first step's odd hand layout stays; only the new step's
+           line is laid out. */
+        check(
+          string,
+          "second step chains onto the first",
+          "theorem thm = 1 + 4 == 5 proof \n"
+          ++ "from 1 + 4 do step end;\n"
+          ++ "  from 5 == 5 do step end\n"
+          ++ "  in?",
+          serialize(out),
+        );
+      },
+    ),
+    test_case(
+      "reflow=false proof patch still splices locally",
+      `Quick,
+      () => {
+        let statement = "forall x:(([Int])) ->  x  ==  x";
+        let target = "theorem t = " ++ statement ++ " proof ? in t";
+        let out =
+          patch_proof(
+            ~reflow=false,
+            target,
+            "theorem u = 1 == 1 proof from 1 do step end in u",
+          );
+        check_contains(~msg="statement intact", out, statement);
+        check_contains(~msg="patch landed", out, "from 1 do step end");
+      },
+    ),
+    test_case(
+      "remove patch splices a mid-chain step and its semicolon",
+      `Quick,
+      () => {
+        let src = "theorem t = 1 + 4 == 5 proof from 1 + 4 do step end; from 1 + 3 do step end; from 5 == 5 do step end in t";
+        let z = parse_zipper(src);
+        let target_id =
+          switch (find_theorem_proof(zipper_term(z))) {
+          | Some(p) =>
+            switch (find_proofs(is_focus_step, p)) {
+            | [_, second, _] => Proof.rep_id(second)
+            | _ => Alcotest.fail("expected three focus steps")
+            }
+          | None => Alcotest.fail("no proof")
+          };
+        let out =
+          Haz3lcore.EditorTransform.apply_patch(
+            z,
+            Haz3lcore.EditorTransform.mk_proof_remove_patch(~target_id),
+          )
+          |> serialize;
+        check(
+          bool,
+          "removed step is gone — got:\n" ++ out,
+          false,
+          contains_substring(out, "1 + 3"),
+        );
+        check_contains(~msg="first step kept", out, "from 1 + 4 do step end");
+        check_contains(
+          ~msg="third step kept",
+          out,
+          "from 5 == 5 do step end",
+        );
+        /* The `;` went with the step: the result reparses to a two-step
+         * chain with no hole where the step was. */
+        let reparsed =
+          switch (find_theorem_proof(parse_exp(out))) {
+          | Some(p) => p
+          | None => Alcotest.fail("no proof after removal: " ++ out)
+          };
+        check(
+          int,
+          "two steps remain",
+          2,
+          List.length(find_proofs(is_focus_step, reparsed)),
+        );
+        check(
+          bool,
+          "no hole left behind — got:\n" ++ out,
+          false,
+          Proof.has_hole(reparsed),
+        );
+      },
+    ),
+    test_case(
+      "remove patch on the sole step leaves a hole proof",
+      `Quick,
+      () => {
+        let src = "theorem t = 1 + 4 == 5 proof from 1 + 4 do step end in t";
+        let z = parse_zipper(src);
+        let target_id =
+          switch (find_theorem_proof(zipper_term(z))) {
+          | Some(p) => Proof.rep_id(p)
+          | None => Alcotest.fail("no proof")
+          };
+        let out =
+          Haz3lcore.EditorTransform.apply_patch(
+            z,
+            Haz3lcore.EditorTransform.mk_proof_remove_patch(~target_id),
+          )
+          |> serialize;
+        check(
+          bool,
+          "step is gone — got:\n" ++ out,
+          false,
+          contains_substring(out, "step"),
+        );
+        let reparsed =
+          switch (find_theorem_proof(parse_exp(out))) {
+          | Some(p) => p
+          | None => Alcotest.fail("no proof after removal: " ++ out)
+          };
+        check(
+          bool,
+          "an empty proof (hole) remains",
+          true,
+          Proof.has_hole(reparsed),
+        );
+      },
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/Test_Undo.re</code> · Undo restores a step deleted from the stepper.</summary>

<!-- changetour:hunk file="test/Test_Undo.re" summary="Undo restores a step deleted from the stepper." baseBlob="71bcf80c89237f6088120f1075504fff40601cab" -->

```diff
@@ -306,5 +306,77 @@ let tests = (
         );
       },
     ),
+    test_case(
+      "undo puts back a step deleted from the stepper, with the steps inside it",
+      `Quick,
+      () => {
+        let z =
+          Test_EditorTransform.parse_zipper(
+            "theorem t = forall (b : Bool) -> b || false == b proof induction b | true => from true || false do step end | false => from false || false do step end end; ? in t",
+          );
+        let induction =
+          switch (Test_EditorTransform.(find_theorem_proof(zipper_term(z)))) {
+          | Some({term: Seq(induction, _), _}) => induction
+          | _ => fail("no induction chained before a hole")
+          };
+        let m0 = mk_model();
+        let scratch =
+          switch (m0.current.editors) {
+          | Scratch(s) => s
+          | _ => fail("not in scratch mode")
+          };
+        let scratchpad = List.nth_exn(scratch.scratchpads, scratch.current);
+        let agent =
+          switch (scratchpad.kind) {
+          | Code({agent, _}) => agent
+          | Drv(_) => fail("not a code slide")
+          };
+        let scratchpad = {
+          ...scratchpad,
+          kind:
+            Code({
+              editor:
+                CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z)),
+              agent,
+            }),
+        };
+        let m0 = {
+          ...m0,
+          current: {
+            ...m0.current,
+            editors:
+              Scratch({
+                ...scratch,
+                scratchpads:
+                  Util.ListUtil.put_nth(
+                    scratch.current,
+                    scratchpad,
+                    scratch.scratchpads,
+                  ),
+              }),
+          },
+        };
+        let t0 = text_of(m0);
+        let m1 =
+          apply(
+            m0,
+            Editors(
+              Scratch(
+                CellAction(
+                  PatchMainEditor(StepperPicker.Patches.remove(induction)),
+                ),
+              ),
+            ),
+          );
+        check(
+          string,
+          "the delete took the induction and its `;`",
+          "theorem t = forall (b : Bool) -> b || false == b proof ? in t",
+          text_of(m1),
+        );
+        let m2 = apply(m1, undo);
+        check(string, "undo restores the text", t0, text_of(m2));
+      },
+    ),
   ],
 );
```

</details>

<details open>
<summary><code>src/web/app/editors/cell/CellEditor.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/cell/CellEditor.re" baseBlob="cab55240f6386acdee5a9c7b7bdcac3a99bb0b99" -->

```diff
@@ -53,7 +53,15 @@ module Update = {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
     | MainEditor(CodeEditable.Update.t)
-    | ResultAction(EvalResult.Update.t);
+    | ResultAction(EvalResult.Update.t)
+    /* Apply a syntactic rewrite to the main editor's zipper. Emitted by
+     * proof-stepper views (via the `~edit_syntax` callback plumbed
+     * through EvalResult / Theorems / StepperView) when a step UI
+     * commits a structural change to the underlying `Theorem` / `Proof.t`
+     * tree. The patch is consumed via `EditorTransform.apply_patch`,
+     * which re-segments the rewritten expression and threads it back
+     * through `CaretPreserving.transform` so the user's caret survives. */
+    | PatchMainEditor(EditorTransform.patch);
 
   let update = (~settings, action, model: Model.t) => {
     switch (action) {
```

</details>

<details open>
<summary><code>src/web/app/editors/cell/CellEditor.re</code> · Applying a patch to the main editor's zipper.</summary>

<!-- changetour:hunk file="src/web/app/editors/cell/CellEditor.re" summary="Applying a patch to the main editor's zipper." baseBlob="cab55240f6386acdee5a9c7b7bdcac3a99bb0b99" -->

```diff
@@ -91,6 +99,22 @@ module Update = {
           result: updated.model,
         },
       };
+    /* A patch comes from a click elsewhere, which leaves the caret where it
+     * was, so the view stays where the user is rather than going back to
+     * the caret. */
+    | PatchMainEditor(patch) =>
+      CodeWithStatics.StaticsDebounce.force_on_next := true; // Avoid debounce because these are triggered by clicks.
+      let new_zipper =
+        EditorTransform.apply_patch(model.editor.editor.state.zipper, patch);
+      let new_inner_editor = Editor.Model.mk(~root=Exp, new_zipper);
+      {
+        ...model,
+        editor: {
+          ...model.editor,
+          editor: new_inner_editor,
+        },
+      }
+      |> Updated.return(~scroll=IfCaretVisible);
     };
   };
 
```

</details>

<details open>
<summary><code>src/web/app/editors/cell/CellEditor.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/cell/CellEditor.re" baseBlob="cab55240f6386acdee5a9c7b7bdcac3a99bb0b99" -->

```diff
@@ -256,6 +280,14 @@ module View = {
             Effect.Many([
               signal(MakeActive(MainEditor)),
               inject(MainEditor(Perform(Move(Goal(TileId(id)))))),
+            ])
+          | ReturnToEditor =>
+            Effect.Many([
+              signal(MakeActive(MainEditor)),
+              Effect.of_sync_fun(
+                () => Haz3lcore.FocusEffect.schedule_cell(),
+                (),
+              ),
             ]),
         ~inject=a => inject(ResultAction(a)),
         ~selected={
```

</details>

<details open>
<summary><code>src/web/app/editors/cell/CellEditor.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/cell/CellEditor.re" baseBlob="cab55240f6386acdee5a9c7b7bdcac3a99bb0b99" -->

```diff
@@ -266,6 +298,16 @@ module View = {
         },
         ~result_kind?,
         ~locked,
+        ~edit_syntax=patch => inject(PatchMainEditor(patch)),
+        /* Sub-editor capability: proof-stepper views render slices of
+         * this cell's main editor (scrutinees, case patterns) as live
+         * splices, and route their edits back through MainEditor —
+         * the same model + inject the top editor view uses below. */
+        ~main_editor=
+          CodeEditable.Channel.{
+            model: model.editor,
+            inject: action => inject(MainEditor(action)),
+          },
         model.result,
       );
     let editor =
```

</details>

<details open>
<summary><code>src/web/view/CodeExerciseMode.re</code> · Code exercises route patches like edits.</summary>

<!-- changetour:hunk file="src/web/view/CodeExerciseMode.re" summary="Code exercises route patches like edits." baseBlob="5221783d8d8e7a803a1dd8127e89752b26046a37" -->

```diff
@@ -383,17 +383,25 @@ module Update = {
         };
       | None => Updated.return_quiet(model)
       }
-    | Editor(pos, ResultAction(result_action) as action)
+    | Editor(pos, (ResultAction(_) | PatchMainEditor(_)) as action)
         when
           CodeExercise.is_editable(pos, ~instructor_mode)
-          || EvalResult.Update.applies_to_read_only(result_action) =>
+          || (
+            switch (action) {
+            | ResultAction(result_action) =>
+              EvalResult.Update.applies_to_read_only(result_action)
+            | MainEditor(_)
+            | PatchMainEditor(_) => false
+            }
+          ) =>
       let cell = CodeExercise.get_stitched(pos, model.cells);
       let* new_cell = CellEditor.Update.update(~settings, action, cell);
       {
         ...model,
         cells: CodeExercise.put_stitched(pos, model.cells, new_cell),
       };
-    | Editor(_, ResultAction(_)) => Updated.raise_invalid_action(model) // TODO: I think this case should never happen
+    | Editor(_, ResultAction(_) | PatchMainEditor(_)) =>
+      Updated.raise_invalid_action(model) // TODO: I think this case should never happen
     | RefreshStatics =>
       CodeWithStatics.StaticsDebounce.force_on_next := true;
       model |> Updated.return_quiet(~recalculate=true);
```

</details>

<details open>
<summary><code>src/web/view/DerivationExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/DerivationExerciseMode.re" baseBlob="c9323a1f42b3ffe42f541fbe79e7f5e077921f2d" -->

```diff
@@ -335,6 +335,13 @@ module Update = {
         ...model,
         cells: DerivationExercise.put_stitched(pos, model.cells, new_cell),
       };
+    | Editor(pos, PatchMainEditor(_) as action) =>
+      let cell = DerivationExercise.get_stitched(pos, model.cells);
+      let* new_cell = CellEditor.Update.update(~settings, action, cell);
+      {
+        ...model,
+        cells: DerivationExercise.put_stitched(pos, model.cells, new_cell),
+      };
     | Editor(_, ResultAction(_)) => Updated.return_quiet(model)
     | MapEditor(f) =>
       let editors = model.editors |> f;
```

</details>

<details open>
<summary><code>src/web/view/TheoremExerciseMode.re</code></summary>

<!-- changetour:hunk file="src/web/view/TheoremExerciseMode.re" baseBlob="47255a1a9282ff545b4446a3172307c201b6eed8" -->

```diff
@@ -270,6 +270,20 @@ module Update = {
           theorem: new_cell,
         },
       };
+    | Theorem(PatchMainEditor(patch)) =>
+      let* new_cell =
+        CellEditor.Update.update(
+          ~settings,
+          PatchMainEditor(patch),
+          model.cells.theorem,
+        );
+      {
+        ...model,
+        cells: {
+          ...model.cells,
+          theorem: new_cell,
+        },
+      };
     | Theorem(MainEditor(_)) =>
       print_endline("Instructor-only action");
       Updated.return_quiet(model);
```

</details>

<details open>
<summary><code>src/web/view/TutorialMode.re</code> · Tutorials route patches like edits.</summary>

<!-- changetour:hunk file="src/web/view/TutorialMode.re" summary="Tutorials route patches like edits." baseBlob="76bed29c1ad9647aba9a75f5d32e506cc1fe69c9" -->

```diff
@@ -167,17 +167,25 @@ module Update = {
         };
       | None => Updated.return_quiet(model)
       }
-    | Editor(pos, ResultAction(result_action) as action)
+    | Editor(pos, (ResultAction(_) | PatchMainEditor(_)) as action)
         when
           Tutorial.is_editable(pos, ~instructor_mode)
-          || EvalResult.Update.applies_to_read_only(result_action) =>
+          || (
+            switch (action) {
+            | ResultAction(result_action) =>
+              EvalResult.Update.applies_to_read_only(result_action)
+            | MainEditor(_)
+            | PatchMainEditor(_) => false
+            }
+          ) =>
       let cell = Tutorial.get_stitched(pos, model.cells);
       let* new_cell = CellEditor.Update.update(~settings, action, cell);
       {
         ...model,
         cells: Tutorial.put_stitched(pos, model.cells, new_cell),
       };
-    | Editor(_, ResultAction(_)) => Updated.raise_invalid_action(model) // TODO: I think this case should never happen
+    | Editor(_, ResultAction(_) | PatchMainEditor(_)) =>
+      Updated.raise_invalid_action(model) // TODO: I think this case should never happen
     | RefreshStatics =>
       CodeWithStatics.StaticsDebounce.force_on_next := true;
       model |> Updated.return_quiet(~recalculate=true);
```

</details>

<details>
<summary><code>test/Test_ProofLayout.re</code></summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" baseBlob="5ea181b4fcf03751a6702dc6095418da64e06caa" -->

```diff
@@ -1,4 +1,11 @@
-/* How theorems and their proofs are laid out by the pretty printer. */
+open Alcotest;
+open Language;
+open Test_Evaluator_Prelude;
+open Poly;
+
+/* How theorems and their proofs are laid out: by the pretty printer over a
+   whole program, and after an edit to a proof, which lays out only that
+   theorem's proof. */
 
 let layout = Test_PrettyPrint.test_format_seg;
 
```

</details>

<details>
<summary><code>test/Test_ProofLayout.re</code> · Layout tests for a hand-formatted program, and for reflow after an edit.</summary>

<!-- changetour:hunk file="test/Test_ProofLayout.re" summary="Layout tests for a hand-formatted program, and for reflow after an edit." baseBlob="5ea181b4fcf03751a6702dc6095418da64e06caa" -->

```diff
@@ -294,4 +301,441 @@ f|},
   ),
 ];
 
-let tests = [("ProofLayout.Forms", form_tests)];
+/* A hand-formatted program of theorems about lists. It has no `$e`
+   selectors: the fast parser doesn't read them, and the typing parser
+   takes seconds on a program this long. */
+let examples = {|let rev = fun xs -> case xs | [] => [] | x :: t => rev(t) @ [x] end in
+let total = fun prices -> case prices | [] => 0 | p :: rest => p + total(rest) end in
+let add = fun (acc, p) -> acc + p in
+
+# Warm-ups #
+theorem occurrences = (1 + 1) * (1 + 1) == 4 proof
+  from 1 + 1 at 2 do step end;
+  from 1 + 1 do step end;
+  from 2 * 2 do step end;
+  step
+in
+theorem nested = (2 + 3) * 2 == 10 proof
+  from (2 + 3) * 2 do
+    from 2 + 3 do step end;
+    step
+  end;
+  step
+in
+theorem algebra = 4 / 2 == 2 proof
+  from 4 / 2 do algebra 2 end end;
+  step
+in
+# Under a binder x is a fixed, arbitrary Int. #
+theorem under_fun = (fun x: Int -> x + 0) == (fun x: Int -> x) proof
+  from x + 0 do algebra x end end;
+  rewrite refl end
+in
+
+# Lists #
+theorem rev_nil = rev([]) == [] proof
+  from rev([]) do step end;
+  rewrite refl end
+in
+theorem rev_cons = forall x: Int -> forall t: [Int] -> rev(x :: t) == rev(t) @ [x] proof
+  from rev(x :: t) do step end;
+  rewrite refl end
+in
+theorem app_cons = forall y: Int -> forall l: [Int] -> forall m: [Int] -> (y :: l) @ m == y :: (l @ m) proof
+  from (y :: l) @ m do step end;
+  rewrite refl end
+in
+theorem snoc = forall xs: [Int] -> forall x: Int -> rev(xs @ [x]) == x :: rev(xs) proof
+  induction xs
+  | [] =>
+    from rev([]) do rewrite rev_nil end end;
+    from rev([] @ [x]) do
+      from [] @ [x] do step end;
+      step;
+      from rev([]) do step end;
+      step
+    end;
+    from x :: [] do step end;
+    rewrite refl end
+  | y :: t =>
+    from (y :: t) @ [x] do rewrite app_cons end end;
+    from rev(y :: (t @ [x])) do rewrite rev_cons end end;
+    from rev(t @ [x]) do rewrite ih_t end end;
+    from (x :: rev(t)) @ [y] do rewrite app_cons end end;
+    from rev(y :: t) do rewrite rev_cons end end;
+    rewrite refl end
+  end
+in
+theorem invol = forall xs: [Int] -> rev(rev(xs)) == xs proof
+  induction xs
+  | [] =>
+    from rev([]) do rewrite rev_nil end end;
+    from rev([]) do rewrite rev_nil end end;
+    rewrite refl end
+  | x :: t =>
+    from rev(x :: t) do rewrite rev_cons end end;
+    from rev(rev(t) @ [x]) do rewrite snoc end end;
+    from rev(rev(t)) do rewrite ih_t end end;
+    rewrite refl end
+  end
+in
+
+# A simple total and a fold-based fast total agree #
+theorem total_nil = total([]) == 0 proof
+  from total([]) do step end;
+  rewrite refl end
+in
+theorem total_cons = forall p: Int -> forall rest: [Int] -> total(p :: rest) == p + total(rest) proof
+  from total(p :: rest) do step end;
+  rewrite refl end
+in
+theorem fold_nil = forall a: Int -> fold_left([], add, a) == a proof
+  from fold_left([], add, a) do step end;
+  rewrite refl end
+in
+theorem fold_cons = forall h: Int -> forall t: [Int] -> forall a: Int -> fold_left(h :: t, add, a) == fold_left(t, add, a + h) proof
+  from fold_left(h :: t, add, a) do step; from add(a, h) do step end; step end;
+  from fold_left(t, add, a + h) do step end;
+  rewrite refl end
+in
+theorem shuffle = forall a: Int -> forall b: Int -> forall c: Int -> a + (b + c) == (a + b) + c proof
+  from a + (b + c) do algebra (a + b) + c end end;
+  rewrite refl end
+in
+theorem total_acc = forall prices: [Int] -> forall acc: Int -> acc + total(prices) == fold_left(prices, add, acc) proof
+  generalize acc => induction prices
+  | [] => forall acc =>
+    from total([]) do rewrite total_nil end end;
+    from fold_left([], add, acc) do rewrite fold_nil end end;
+    from acc + 0 do algebra acc end end;
+    rewrite refl end
+  | p :: rest => forall acc =>
+    from total(p :: rest) do rewrite total_cons end end;
+    from fold_left(p :: rest, add, acc) do rewrite fold_cons end end;
+    from acc + (p + total(rest)) do rewrite shuffle end end;
+    from fold_left(rest, add, acc + p) do rewriteleft ih_rest end end;
+    rewrite refl end
+  end
+in
+theorem totals_agree = forall prices: [Int] -> total(prices) == fold_left(prices, add, 0) proof
+  from fold_left(prices, add, 0) do rewriteleft total_acc end end;
+  from 0 + total(prices) do algebra total(prices) end end;
+  rewrite refl end
+in
+
+# To try: #
+theorem app_assoc = forall xs: [Int] -> forall ys: [Int] -> forall zs: [Int] -> (xs @ ys) @ zs == xs @ (ys @ zs) proof
+  induction xs
+  | [] => ?
+  | x :: t => ?
+  end
+in
+0|};
+
+/* The theorems of `examples` whose proofs are written as the pretty printer
+   lays them out. */
+let canonical_theorems = [
+  "occurrences",
+  "nested",
+  "algebra",
+  "under_fun",
+  "rev_nil",
+  "rev_cons",
+  "app_cons",
+  "snoc",
+  "invol",
+  "total_nil",
+  "total_cons",
+  "fold_nil",
+  "shuffle",
+  "totals_agree",
+  "app_assoc",
+];
+
+let fold_cons_proof = {|proof
+  from fold_left(h :: t, add, a) do
+    step;
+    from add(a, h) do step end;
+    step
+  end;
+  from fold_left(t, add, a + h) do step end;
+  rewrite refl end
+in|};
+
+let total_acc_proof = {|proof
+  generalize acc =>
+    induction prices
+    | [] =>
+      forall acc =>
+        from total([]) do rewrite total_nil end end;
+        from fold_left([], add, acc) do rewrite fold_nil end end;
+        from acc + 0 do algebra acc end end;
+        rewrite refl end
+    | p :: rest =>
+      forall acc =>
+        from total(p :: rest) do rewrite total_cons end end;
+        from fold_left(p :: rest, add, acc) do rewrite fold_cons end end;
+        from acc + (p + total(rest)) do rewrite shuffle end end;
+        from fold_left(rest, add, acc + p) do rewriteleft ih_rest end end;
+        rewrite refl end
+    end
+in|};
+
+let check_contains = Test_EditorTransform.check_contains;
+
+/* Parses as the editor does when it loads text, which takes a fraction of
+   the time that typing the examples in does. */
+let parse_zipper = (text: string): Haz3lcore.Zipper.t =>
+  switch (
+    Haz3lcore.PersistentZipper.parse_text(~source="test", ~root=Exp, text)
+  ) {
+  | Some(z) => z
+  | None => Alcotest.fail("Failed to parse: " ++ text)
+  };
+
+let examples_zipper = lazy(parse_zipper(examples));
+
+let format = (z: Haz3lcore.Zipper.t): string =>
+  Haz3lcore.Zipper.unselect_and_zip(z)
+  |> Haz3lcore.PrettySegment.prettify
+  |> Haz3lcore.Printer.of_segment(~holes="?");
+
+let formatted_examples = lazy(format(Lazy.force(examples_zipper)));
+
+let examples_tests = [
+  test_case(
+    "formatting the examples twice changes nothing",
+    `Quick,
+    () => {
+      let once = Lazy.force(formatted_examples);
+      check(string, "idempotent", once, format(parse_zipper(once)));
+    },
+  ),
+  test_case("the formatted examples parse to the same program", `Quick, () =>
+    check(
+      dhexp_typ,
+      "same term",
+      Test_EditorTransform.zipper_term(Lazy.force(examples_zipper)),
+      Test_EditorTransform.zipper_term(
+        parse_zipper(Lazy.force(formatted_examples)),
+      ),
+    )
+  ),
+  test_case(
+    "the examples' proofs, formatted",
+    `Quick,
+    () => {
+      let formatted = Lazy.force(formatted_examples);
+      /* A statement that fits its line leaves the proof as it was written. */
+      check_contains(
+        ~msg="nested",
+        formatted,
+        {|theorem nested = (2 + 3) * 2 == 10 proof
+  from (2 + 3) * 2 do
+    from 2 + 3 do step end;
+    step
+  end;
+  step
+in|},
+      );
+      check_contains(
+        ~msg="snoc",
+        formatted,
+        {|theorem snoc = forall xs : [Int] ->
+  forall x : Int -> rev(xs @ [x]) == x :: rev(xs)
+proof
+  induction xs
+  | [] =>
+    from rev([]) do rewrite rev_nil end end;
+    from rev([] @ [x]) do
+      from [] @ [x] do step end;
+      step;
+      from rev([]) do step end;
+      step
+    end;
+    from x :: [] do step end;
+    rewrite refl end
+  | y :: t =>
+    from (y :: t) @ [x] do rewrite app_cons end end;
+    from rev(y :: (t @ [x])) do rewrite rev_cons end end;
+    from rev(t @ [x]) do rewrite ih_t end end;
+    from (x :: rev(t)) @ [y] do rewrite app_cons end end;
+    from rev(y :: t) do rewrite rev_cons end end;
+    rewrite refl end
+  end
+in|},
+      );
+      check_contains(~msg="fold_cons", formatted, fold_cons_proof);
+      check_contains(~msg="total_acc", formatted, total_acc_proof);
+      check_contains(
+        ~msg="app_assoc",
+        formatted,
+        {|proof
+  induction xs
+  | [] => ?
+  | x :: t => ?
+  end
+in
+0|},
+      );
+    },
+  ),
+];
+
+// Edits
+
+module Edit = {
+  let zipper_term = Test_EditorTransform.zipper_term;
+  let serialize = Test_EditorTransform.serialize;
+
+  /* The proof of the theorem named `name`. */
+  let proof_of = (name: string, e: Exp.t): Proof.t => {
+    let found = ref(None);
+    let f_exp = (continue, e: Exp.t): Exp.t => {
+      switch (e.term) {
+      | Theorem({term: Var(x), _}, _, proof, _) when x == name =>
+        found := Some(proof)
+      | _ => ()
+      };
+      continue(e);
+    };
+    let _ = TermBase.Exp.map_term(~f_exp, e);
+    switch (found^) {
+    | Some(proof) => proof
+    | None => Alcotest.fail("no theorem named " ++ name)
+    };
+  };
+
+  let rec last_step = (p: Proof.t): Proof.t =>
+    switch (p.term) {
+    | Seq(_, rest) => last_step(rest)
+    | _ => p
+    };
+
+  /* Replaces the node `target` picks from the proof of `name`. */
+  let patch =
+      (
+        ~target: Proof.t => Proof.t=p => p,
+        ~replacement: Proof.t => Proof.t,
+        name: string,
+        z: Haz3lcore.Zipper.t,
+      )
+      : Haz3lcore.Zipper.t => {
+    let target = target(proof_of(name, zipper_term(z)));
+    Haz3lcore.EditorTransform.apply_patch(
+      z,
+      Haz3lcore.EditorTransform.mk_proof_patch(
+        ~target_id=Proof.rep_id(target),
+        replacement(target),
+      ),
+    );
+  };
+
+  /* What the stepper does to take a step at the end of a proof. */
+  let add_step = (step: Proof.t) =>
+    patch(~target=last_step, ~replacement=last =>
+      Proof.fresh(Seq(last, step))
+    );
+
+  let eval_step = () => Proof.fresh(EvalStep);
+
+  /* `text` with the first `before` replaced by `after`. */
+  let replace_first = (~before: string, ~after: string, text: string) =>
+    Str.replace_first(Str.regexp_string(before), after, text);
+
+  let tests = [
+    test_case(
+      "laying out a proof that is already laid out changes nothing",
+      `Quick,
+      () => {
+        let z = Lazy.force(examples_zipper);
+        List.iter(
+          ~f=
+            name =>
+              check(
+                string,
+                name,
+                serialize(z),
+                serialize(patch(~replacement=p => p, name, z)),
+              ),
+          canonical_theorems,
+        );
+      },
+    ),
+    test_case(
+      "an edit that changes nothing keeps the proof's hand layout",
+      `Quick,
+      () => {
+        /* The examples write fold_cons's first focus on one line, where
+           the printer would make it a block. */
+        let z = Lazy.force(examples_zipper);
+        check(
+          string,
+          "fold_cons",
+          serialize(z),
+          serialize(patch(~replacement=p => p, "fold_cons", z)),
+        );
+      },
+    ),
+    test_case(
+      "a step added to a proof of several adds one line",
+      `Quick,
+      () => {
+        let z = Lazy.force(examples_zipper);
+        check(
+          string,
+          "occurrences",
+          replace_first(
+            ~before="  from 2 * 2 do step end;\n  step\nin",
+            ~after="  from 2 * 2 do step end;\n  step;\n  step\nin",
+            serialize(z),
+          ),
+          serialize(add_step(eval_step(), "occurrences", z)),
+        );
+      },
+    ),
+    test_case(
+      "a first step stays on the theorem's line, a second makes a block",
+      `Quick,
+      () => {
+        let z = parse_zipper("theorem t = 1 == 1 proof ? in t");
+        let z = patch(~replacement=_ => eval_step(), "t", z);
+        check(
+          string,
+          "one step",
+          "theorem t = 1 == 1 proof step in t",
+          serialize(z),
+        );
+        let z = add_step(eval_step(), "t", z);
+        check(
+          string,
+          "two steps",
+          "theorem t = 1 == 1 proof\n  step;\n  step\nin t",
+          serialize(z),
+        );
+      },
+    ),
+    test_case(
+      "a proof is indented from where its theorem sits",
+      `Quick,
+      () => {
+        let z =
+          parse_zipper(
+            "let f = fun x ->\n  theorem t = 1 == 1 proof step in\n  t\nin f",
+          );
+        check(
+          string,
+          "nested theorem",
+          "let f = fun x ->\n  theorem t = 1 == 1 proof\n    step;\n    step\n  in\n  t\nin f",
+          serialize(add_step(eval_step(), "t", z)),
+        );
+      },
+    ),
+  ];
+};
+
+let tests = [
+  ("ProofLayout.Forms", form_tests),
+  ("ProofLayout.Examples", examples_tests),
+  ("ProofLayout.Edits", Edit.tests),
+];
```

</details>

Rows for an unwritten proof are keyed by the id of the hole that completion supplies. Completion used to mint that id afresh on every edit, so editing a theorem's statement lost the rows. `stable_hole_ids` derives an added hole's id from its tile, child and position.

<details open>
<summary><code>src/haz3lcore/derived/CanonicalCompletion.re</code> · `stable_hole_ids`: a completed hole's id derived from its place in its tile.</summary>

<!-- changetour:hunk file="src/haz3lcore/derived/CanonicalCompletion.re" summary="`stable_hole_ids`: a completed hole's id derived from its place in its tile." baseBlob="50abf78d27a8f7da7bfd824f57bbd8971edd585b" -->

```diff
@@ -2690,6 +2690,65 @@ let derive_insertions =
      });
 };
 
+/* `completed` with each hole that completing `input` added inside a tile
+   given an id derived from that tile, the child it is in and its place
+   there. The final regrout mints a hole's id afresh on every run, so
+   without this an edit elsewhere in the tile, such as to a theorem's
+   statement, gives the hole a new id, and whatever is keyed by it, such
+   as the stepper rows of the theorem's unwritten proof, loses track of
+   it. */
+let stable_hole_ids = (~input: Segment.t, completed: Segment.t): Segment.t => {
+  let input_ids = Stdlib.Hashtbl.create(256);
+  List.iter(
+    ~f=id => Stdlib.Hashtbl.replace(input_ids, id, ()),
+    Segment.ids(input),
+  );
+  let rec in_tile = (t: Tile.t): Tile.t => {
+    ...t,
+    children:
+      List.mapi(
+        ~f=
+          (k, child) => {
+            let added = ref(0);
+            List.map(
+              ~f=
+                (p: Piece.t) =>
+                  switch (p) {
+                  | Grout(g) when !Stdlib.Hashtbl.mem(input_ids, g.id) =>
+                    let id =
+                      Id.derive(
+                        ~salt=sprintf("hole %d %d", k, added^),
+                        t.id,
+                      );
+                    added := added^ + 1;
+                    Piece.Grout({
+                      ...g,
+                      id,
+                    });
+                  | Tile(t) => Piece.Tile(in_tile(t))
+                  | Grout(_)
+                  | Secondary(_)
+                  | Projector(_) => p
+                  },
+              child,
+            );
+          },
+        t.children,
+      ),
+  };
+  List.map(
+    ~f=
+      (p: Piece.t) =>
+        switch (p) {
+        | Tile(t) => Piece.Tile(in_tile(t))
+        | Grout(_)
+        | Secondary(_)
+        | Projector(_) => p
+        },
+    completed,
+  );
+};
+
 /* === Integration Points === */
 
 let for_make_term = (seg: Segment.t): (Segment.t, list(shard_record)) => {
```

</details>

<details open>
<summary><code>src/haz3lcore/lang/MakeTerm.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/lang/MakeTerm.re" baseBlob="50dab0c64fae83c7e0c6133cc3fae61d6ba7f021" -->

```diff
@@ -2130,11 +2130,13 @@ let from_zip_for_sem_with_completion = (z: Zipper.t, ~root: Sort.t) => {
   let seg = semantic_source(z);
   let result = CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
   let masks = CanonicalCompletion.masks_of_records(result.shard_records);
+  let completed =
+    CanonicalCompletion.stable_hole_ids(~input=seg, result.completed_seg);
   (
-    go_impl(~masks, result.completed_seg),
+    go_impl(~masks, completed),
     {
       source: seg,
-      completed: result.completed_seg,
+      completed,
     },
   );
 };
```

</details>

<details>
<summary><code>test/Test_CanonicalCompletion.re</code> · A completed theorem's proof hole keeps its id across edits to the statement.</summary>

<!-- changetour:hunk file="test/Test_CanonicalCompletion.re" summary="A completed theorem's proof hole keeps its id across edits to the statement." baseBlob="834263425cf71f92badb48f2947378f4a748305b" -->

```diff
@@ -1996,7 +1996,50 @@ let depth_count_tests = [
   ),
 ];
 
+/* A theorem typed without its proof gets a hole for the proof from
+   completion. Editing the statement keeps the hole's id, which the
+   stepper's rows for the unwritten proof are keyed by. */
+let stable_hole_tests = [
+  test_case(
+    "a completed theorem's proof keeps its id",
+    `Quick,
+    () => {
+      let proof_id = (z: Zipper.t): string => {
+        let found = ref("none");
+        let _: Language.Exp.t =
+          Language.Exp.map_term(
+            ~f_exp=
+              (continue, e: Language.Exp.t) => {
+                switch (e.term) {
+                | Theorem(_, _, proof, _) =>
+                  found := Id.to_string(Language.Proof.rep_id(proof))
+                | _ => ()
+                };
+                continue(e);
+              },
+            MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
+          );
+        found^;
+      };
+      let typed =
+        Test_Editing.perform(
+          Zipper.init(),
+          Test_Editing.mk("theorem t = 1¦"),
+        );
+      let edited = Test_Editing.perform(typed, [Action.Insert("2")]);
+      check(Alcotest.bool, "a theorem", true, proof_id(typed) != "none");
+      check(
+        string_testable,
+        "the proof's id",
+        proof_id(typed),
+        proof_id(edited),
+      );
+    },
+  ),
+];
+
 let tests: list((string, list(Alcotest.test_case(unit)))) = [
+  ("CanonicalCompletion: stable hole ids", stable_hole_tests),
   (
     "CanonicalCompletion: depth",
     run_completion_tests(depth_tests) @ depth_count_tests,
```

</details>

## Sub-editors edit slices of the proof in place

Some parts of a proof are edited in place, inside a row. A sub-editor is a window onto a splice of the main editor. It shares the main editor's zipper, statics and history, so the two can't fall out of sync. A splice is located by a host tile's id plus a path, because term ids change as the user types.

<details open>
<summary><code>src/web/app/editors/code/SubEditor.re</code> · SubEditor.re: splice targets, coordinates, caret edges and confinement.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/SubEditor.re" highlights="new:1-25" summary="SubEditor.re: splice targets, coordinates, caret edges and confinement." baseBlob="61203017cc657324b36c9f71133e9d3271633822" -->

```diff
@@ -0,0 +1,402 @@
+open Util;
+open Haz3lcore;
+
+/* A sub-editor is a window onto one term of the main editor, the
+ * splice. Its pieces are the main editor's pieces, and the zipper,
+ * statics and undo history are the main editor's too, so it can't fall
+ * out of sync with the syntax it shows: an edit in either view edits the
+ * same segment. The stepper uses them to edit slices of a theorem's
+ * proof in place (an induction's scrutinee, a case's pattern, a form's
+ * argument). CodeEditable.View renders them and confines their edits. */
+
+/* Where a splice is: a host tile and a path into it. A term's own id
+ * won't do, because term ids change as the user types (a hole becomes a
+ * var, a var the child of a cons) while the view lags the statics, so a
+ * term-id key goes stale mid-burst and drops keystrokes. The host tile's
+ * id survives any edit inside it. The caller knows the grammar:
+ *
+ *   let scrut =
+ *     Target.child(~anchor=induction_id, 0)
+ *     |> Target.until(Before(NthTile(["|", "=>"], 0)));
+ *
+ *   let pattern = i =>
+ *     Target.child(~anchor=induction_id, 0)
+ *     |> Target.descend(NthTile(["|", "=>"], i), ~child=0);
+ */
+module Target = {
+  /* `NthTile(label, n)`: the n-th (0-based) direct tile piece whose label
+   * matches. Tiles nested inside children are ignored. */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type selector =
+    | NthTile(Label.t, int);
+
+  /* `BeforeOrEnd` is like `Before`, but the segment end when no piece
+   * matches — for ranges bounded by a tile that may legitimately be absent
+   * (e.g. an induction scrutinee when there are no case rules yet). */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type bound =
+    | Start
+    | End
+    | Before(selector)
+    | BeforeOrEnd(selector)
+    | After(selector);
+
+  /* `IntoChild(i)` enters the i-th mold child of the current tile;
+   * `IntoSelected(sel, i)` selects a tile among the current segment's
+   * direct pieces and enters its i-th mold child. */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type step =
+    | IntoChild(int)
+    | IntoSelected(selector, int);
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    anchor: Id.t,
+    steps: list(step),
+    from: bound,
+    until: bound,
+  };
+
+  /* Start at the host tile's i-th child, spanning the whole child. */
+  let child = (~anchor: Id.t, i: int): t => {
+    anchor,
+    steps: [IntoChild(i)],
+    from: Start,
+    until: End,
+  };
+
+  /* Narrow the end of the contiguous range in the current segment. */
+  let until = (until: bound, t: t): t => {
+    ...t,
+    until,
+  };
+
+  /* Narrow the start of the contiguous range in the current segment. */
+  let from = (from: bound, t: t): t => {
+    ...t,
+    from,
+  };
+
+  /* Find a tile in the current segment via `selector`, then continue
+   * locating from that tile's `~child`-th mold child (full span). */
+  let descend = (selector: selector, ~child: int, t: t): t => {
+    anchor: t.anchor,
+    steps: t.steps @ [IntoSelected(selector, child)],
+    from: Start,
+    until: End,
+  };
+
+  let matches_selector = (sel: selector, p: Piece.t): bool =>
+    switch (sel, p) {
+    | (NthTile(label, _), Tile(tile)) =>
+      Label.equal(Tile.label(tile), label)
+    | (NthTile(_, _), _) => false
+    };
+
+  /* Index of the n-th direct piece matching `sel`, or None. */
+  let find_selector_index = (sel: selector, seg: Segment.t): option(int) => {
+    let NthTile(_, n) = sel;
+    let rec go = (i, seen, rest) =>
+      switch (rest) {
+      | [] => None
+      | [p, ...ps] =>
+        if (matches_selector(sel, p)) {
+          seen == n ? Some(i) : go(i + 1, seen + 1, ps);
+        } else {
+          go(i + 1, seen, ps);
+        }
+      };
+    go(0, 0, seg);
+  };
+
+  let find_selected_tile = (sel: selector, seg: Segment.t): option(Base.tile) =>
+    switch (find_selector_index(sel, seg)) {
+    | Some(i) =>
+      switch (List.nth(seg, i)) {
+      | Some(Piece.Tile(tile)) => Some(tile)
+      | _ => None
+      }
+    | None => None
+    };
+
+  /* Inclusive start / exclusive end index for a range bound. */
+  let bound_index = (bound: bound, seg: Segment.t): option(int) =>
+    switch (bound) {
+    | Start => Some(0)
+    | End => Some(List.length(seg))
+    | Before(sel) => find_selector_index(sel, seg)
+    | BeforeOrEnd(sel) =>
+      Some(
+        find_selector_index(sel, seg)
+        |> Option.value(~default=List.length(seg)),
+      )
+    | After(sel) =>
+      switch (find_selector_index(sel, seg)) {
+      | Some(i) => Some(i + 1)
+      | None => None
+      }
+    };
+
+  let slice =
+      (seg: Segment.t, ~from: bound, ~until: bound): option(Segment.t) => {
+    open OptUtil.Syntax;
+    let* start = bound_index(from, seg);
+    let* stop = bound_index(until, seg);
+    start <= stop && start >= 0 && stop <= List.length(seg)
+      ? Some(ListUtil.sublist((start, stop), seg)) : None;
+  };
+
+  type cursor =
+    | AtTile(Base.tile)
+    | AtSegment(Segment.t);
+
+  let apply_step = (cur: cursor, step: step): option(cursor) => {
+    OptUtil.Syntax.(
+      switch (cur, step) {
+      | (AtTile(tile), IntoChild(i)) =>
+        let+ child = List.nth(tile.children, i);
+        AtSegment(child);
+      | (AtSegment(seg), IntoSelected(sel, i)) =>
+        let* tile = find_selected_tile(sel, seg);
+        let+ child = List.nth(tile.children, i);
+        AtSegment(child);
+      | (AtSegment(_), IntoChild(_))
+      | (AtTile(_), IntoSelected(_)) => None
+      }
+    );
+  };
+
+  /* None when the anchor, a step or the range can't be found, which
+   * callers take as a passing state mid-rewrite. */
+  let resolve = (target: t, root: Segment.t): option(Segment.t) => {
+    open OptUtil.Syntax;
+    let rec find_tile = (seg: Segment.t): option(Base.tile) =>
+      List.find_map(
+        ~f=
+          (p: Piece.t) =>
+            switch (p) {
+            | Tile(tile) when Id.equal(tile.id, target.anchor) => Some(tile)
+            | Tile(tile) => List.find_map(~f=find_tile, tile.children)
+            | Grout(_)
+            | Secondary(_)
+            | Projector(_) => None
+            },
+        seg,
+      );
+    let* tile = find_tile(root);
+    let* cur =
+      List.fold_left(
+        ~f=
+          (cur, step) => {
+            let* cur = cur;
+            apply_step(cur, step);
+          },
+        ~init=Some(AtTile(tile)),
+        target.steps,
+      );
+    switch (cur) {
+    | AtSegment(seg) => slice(seg, ~from=target.from, ~until=target.until)
+    | AtTile(_) => None
+    };
+  };
+};
+
+type t = {
+  /* Kept so that the view's actions can be confined to the splice. */
+  target: Target.t,
+  /* Measured from a local origin. It measures exactly the splice's
+   * pieces, so it also answers whether a piece is in the splice. */
+  splice: CachedSyntax.splice,
+  /* Where the splice starts and ends in the main editor. */
+  origin: Point.t,
+  last: Point.t,
+};
+
+/* Strips one separator from each end of the slot: the space the host's
+ * layout puts around the term, or a line break with the indentation
+ * beside it. Shown, it would be a stray space in the chip that the user
+ * could delete from the host's syntax. Any more whitespace is the user's
+ * own, mid-typing (`5 ` on the way to `5 + …`), and stays, or the caret
+ * would be stranded outside the splice after it. The caret positions
+ * beside a stripped separator still count as in the splice (see
+ * `caret_in_splice` and `caret_point`). */
+let trim_separators = (seg: Segment.t): Segment.t => {
+  let is_space_piece = (p: Piece.t) =>
+    switch (p) {
+    | Secondary(w) => !Secondary.is_linebreak(w) && !Secondary.is_comment(w)
+    | Tile(_)
+    | Grout(_)
+    | Projector(_) => false
+    };
+  let is_linebreak_piece = (p: Piece.t) =>
+    switch (p) {
+    | Secondary(w) => Secondary.is_linebreak(w)
+    | Tile(_)
+    | Grout(_)
+    | Projector(_) => false
+    };
+  let rec drop_spaces =
+    fun
+    | [p, ...ps] when is_space_piece(p) => drop_spaces(ps)
+    | ps => ps;
+  let leading =
+    fun
+    | [lb, ...rest] when is_linebreak_piece(lb) =>
+      /* linebreak, then the next line's indentation */
+      drop_spaces(rest)
+    | [ws, ...rest] when is_space_piece(ws) => rest
+    | seg => seg;
+  /* Trailing, on the reversed slot: the separator reads
+   * [indentation…, linebreak] there (document order: linebreak, then
+   * the indentation preceding the host's closing delimiter). */
+  let trailing_rev = rev =>
+    switch (drop_spaces(rev)) {
+    | [lb, ...rest] when is_linebreak_piece(lb) => rest
+    | _ =>
+      switch (rev) {
+      | [ws, ...rest] when is_space_piece(ws) => rest
+      | rev => rev
+      }
+    };
+  seg |> leading |> List.rev |> trailing_rev |> List.rev;
+};
+
+/* None when the target can't be resolved, the region is empty or its
+ * pieces aren't measured, as happens mid-rewrite; callers render
+ * read-only until the next pass. */
+let mk = (editor: Editor.t, ~target: Target.t): option(t) => {
+  open OptUtil.Syntax;
+  let syntax: CachedSyntax.t = editor.syntax;
+  let* segment = Target.resolve(target, CachedSyntax.segment(syntax));
+  let segment = trim_separators(segment);
+  let* first = ListUtil.hd_opt(segment);
+  let* last_piece = ListUtil.last_opt(segment);
+  let* m_first =
+    Measured.find_by_id(Piece.id(first), CachedSyntax.measured(syntax));
+  let* m_last =
+    Measured.find_by_id(
+      Piece.id(last_piece),
+      CachedSyntax.measured(syntax),
+    );
+  let measured = Measured.of_segment(segment, syntax.shape_map, Id.Map.empty);
+  Some({
+    target,
+    splice: {
+      segment,
+      measured,
+      projector_list: [],
+    },
+    origin: m_first.origin,
+    last: m_last.last,
+  });
+};
+
+/* A pointer position in the splice, in the main editor's coordinates,
+ * clamped to the splice so the mouse can't put the caret outside it.
+ * A splice over several lines is translated row by row, unclamped. */
+let translate_goal = (sub: t, p: Point.t): Point.t =>
+  if (sub.origin.row == sub.last.row) {
+    Point.{
+      row: sub.origin.row,
+      col: min(sub.origin.col + max(p.col, 0), sub.last.col),
+    };
+  } else {
+    Point.{
+      row: sub.origin.row + p.row,
+      col: p.row == 0 ? sub.origin.col + p.col : p.col,
+    };
+  };
+
+/* Whether either of the caret's neighbours is in the splice. Both count:
+ * at the splice's first position the left neighbour is the whitespace
+ * just outside it. */
+let caret_in_splice = (sub: t, z: Zipper.t): bool => {
+  let mem = (p: Piece.t) =>
+    Measured.find_by_id(Piece.id(p), sub.splice.measured) |> Option.is_some;
+  switch (Siblings.neighbors(ZipperBase.sibs_with_sel(z))) {
+  | (Some(l), _) when mem(l) => true
+  | (_, Some(r)) when mem(r) => true
+  | _ => false
+  };
+};
+
+/* The caret in splice-local coordinates. `Zipper.Caret.point` reads the
+ * piece left of the caret, which in the splice's first piece is the
+ * whitespace outside the splice; there the right neighbour's origin is
+ * used instead, plus the caret's offset into it. */
+let caret_point = (sub: t, z: Zipper.t): option(Point.t) =>
+  switch (Zipper.Caret.point(sub.splice.measured, z)) {
+  | p => Some(p)
+  | exception _ =>
+    switch (Siblings.neighbors(ZipperBase.sibs_with_sel(z))) {
+    | (_, Some(r)) =>
+      Measured.find_by_id(Piece.id(r), sub.splice.measured)
+      |> Option.map(~f=(m: Measured.measurement) =>
+           Point.{
+             row: m.origin.row,
+             col: m.origin.col + Zipper.Caret.offset(z),
+           }
+         )
+    | (Some(l), _) =>
+      Measured.find_by_id(Piece.id(l), sub.splice.measured)
+      |> Option.map(~f=(m: Measured.measurement) => m.last)
+    | _ => None
+    }
+  };
+
+/* At an edge of the splice, deleting outward would eat the host's syntax,
+ * and an arrow key escapes the sub-editor rather than leave the splice.
+ * The edges are on the splice's own level. Only the caret's siblings are
+ * compared: inside `[xyz]`, past the last sibling, the piece to the right
+ * is the `]` of the splice's own tile, which has that tile's id. */
+let caret_at_left = (sub: t, z: Zipper.t): bool =>
+  Zipper.equal_caret(z.caret, Outer)
+  && {
+    open OptUtil.Syntax;
+    let* leftmost = ListUtil.hd_opt(sub.splice.segment);
+    let* right_of_caret = snd(Siblings.neighbors(z.relatives.siblings));
+    Id.equal(Piece.id(leftmost), Piece.id(right_of_caret)) ? Some() : None;
+  }
+  |> Option.is_some;
+
+let caret_at_right = (sub: t, z: Zipper.t): bool =>
+  Zipper.equal_caret(z.caret, Outer)
+  && {
+    open OptUtil.Syntax;
+    let* rightmost = ListUtil.last_opt(sub.splice.segment);
+    let* left_of_caret = fst(Siblings.neighbors(z.relatives.siblings));
+    Id.equal(Piece.id(rightmost), Piece.id(left_of_caret)) ? Some() : None;
+  }
+  |> Option.is_some;
+
+/* Whether a sub-editor's action may run (CodeEditable's PerformConfined),
+ * judged in `update` against the live zipper: the view's key guards see
+ * the zipper of the last render, which is stale during a burst of keys.
+ * None rejects the action. Some(sub) lets it run; a move or select is
+ * then dropped if the caret lands outside the splice, which `sub` still
+ * describes exactly because a move doesn't change piece ids. */
+let confine_pre =
+    (~target: Target.t, ~action: Action.t, editor: Editor.t): option(t) => {
+  open OptUtil.Syntax;
+  let* sub = mk(editor, ~target);
+  let z = editor.state.zipper;
+  if (Action.is_edit(action)) {
+    /* A caret outside the splice would edit some other part of the
+     * buffer, out of sight. */
+    let edge_delete =
+      switch (action) {
+      | Destruct(Local(Left, _)) =>
+        caret_at_left(sub, z) && Selection.is_empty(z.selection)
+      | Destruct(Local(Right, _)) =>
+        caret_at_right(sub, z) && Selection.is_empty(z.selection)
+      | _ => false
+      };
+    caret_in_splice(sub, z) && !edge_delete ? Some(sub) : None;
+  } else {
+    /* Clicking into the splice from outside is itself a move, so moves
+     * are judged by where they land. */
+    Some(
+      sub,
+    );
+  };
+};
```

</details>

<details open>
<summary><code>src/haz3lcore/CachedSyntax.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/CachedSyntax.re" baseBlob="5c47b62b00ee25cc8b099607777d3936b40143f4" -->

```diff
@@ -1,3 +1,11 @@
+/* A segment laid out on its own: what a sub-editor renders of a region
+ * of the main editor's segment. */
+type splice = {
+  segment: Segment.t,
+  measured: Measured.t,
+  projector_list: list(Id.t),
+};
+
 type t = {
   old: bool,
   segment: Segment.t,
```

</details>

<details>
<summary><code>test/Test_SubEditor.re</code> · Sub-editor tests.</summary>

<!-- changetour:hunk file="test/Test_SubEditor.re" summary="Sub-editor tests." baseBlob="d30664b7fef2c14ca7ce0187a13df5d4bb46e51d" -->

```diff
@@ -0,0 +1,533 @@
+/**
+ * Tests for SubEditor.Target resolution, separator trimming, and
+ * update-time confinement. Locators are structural (host tile id +
+ * path) so they survive inner term-id churn.
+ */
+open Alcotest;
+open Haz3lcore;
+open Language;
+open Action;
+open Poly;
+
+module SubEditor = Web.SubEditor;
+module Target = SubEditor.Target;
+
+let seg_string = (seg: Segment.t): string =>
+  Segment.to_string(
+    seg,
+    ~projector_to_segment=_ => [],
+    ~refractor_seg_to_seg=(r, s) => (r, s),
+  );
+
+let check_seg = (msg, expected: string, actual: option(Segment.t)) =>
+  switch (actual) {
+  | None => fail(msg ++ ": resolve returned None")
+  | Some(seg) => check(string, msg, expected, seg_string(seg))
+  };
+
+let mk_tile =
+    (~id=Id.mk(), label: Label.t, children: list(Segment.t)): Base.tile => {
+  let (form, sort) = Form.classify_label(Sort.Exp, label);
+  {
+    id,
+    form,
+    sort,
+    shards: List.init(List.length(label), ~f=i => i),
+    children,
+  };
+};
+
+let tile = (~id=?, label, children): Piece.t =>
+  Piece.Tile(mk_tile(~id?, label, children));
+
+let atom = (~id=?, name: string): Piece.t => tile(~id?, [name], []);
+
+let space = (): Piece.t =>
+  Piece.Secondary(Haz3lcore.Secondary.mk_space(Id.mk()));
+
+let linebreak = (): Piece.t =>
+  Piece.Secondary(Haz3lcore.Secondary.mk_newline(Id.mk()));
+
+/* Synthetic host shaped like `case x | A => 1 | B => 2 end`.
+ * Rule tiles only contain the pattern child; the body is a sibling
+ * (mirrors Form.Rule). A parenthesized nested `| =>` must not affect
+ * direct selectors. */
+let mk_host = () => {
+  let host_id = Id.mk();
+  let scrut_id = Id.mk();
+  let nested_rule = tile(["|", "=>"], [[atom("nested")]]);
+  let child = [
+    atom(~id=scrut_id, "x"),
+    space(),
+    tile(["(", ")"], [[nested_rule, atom("0")]]),
+    space(),
+    tile(["|", "=>"], [[atom("A")]]),
+    atom("1"),
+    space(),
+    tile(["|", "=>"], [[atom("B")]]),
+    atom("2"),
+  ];
+  let host = mk_tile(~id=host_id, ["case", "end"], [child]);
+  (host_id, scrut_id, [Piece.Tile(host)]);
+};
+
+let rule = ["|", "=>"];
+
+let scrut_target = (anchor: Id.t): Target.t =>
+  Target.child(~anchor, 0)
+  |> Target.until(Target.Before(Target.NthTile(rule, 0)));
+
+let pattern_target = (anchor: Id.t, i: int): Target.t =>
+  Target.child(~anchor, 0)
+  |> Target.descend(Target.NthTile(rule, i), ~child=0);
+
+let between_rules_target = (anchor: Id.t): Target.t =>
+  Target.child(~anchor, 0)
+  |> Target.from(Target.After(Target.NthTile(rule, 0)))
+  |> Target.until(Target.Before(Target.NthTile(rule, 1)));
+
+/* --- Resolve --- */
+
+let test_whole_child = () => {
+  let (host_id, _, root) = mk_host();
+  let target = Target.child(~anchor=host_id, 0);
+  check_seg(
+    "whole child",
+    "x (|nested=>0) |A=>1 |B=>2",
+    Target.resolve(target, root),
+  );
+};
+
+let test_prefix_until_first_rule = () => {
+  let (host_id, _, root) = mk_host();
+  check_seg(
+    "scrut prefix",
+    "x (|nested=>0) ",
+    Target.resolve(scrut_target(host_id), root),
+  );
+};
+
+let test_nth_rule_pattern = () => {
+  let (host_id, _, root) = mk_host();
+  check_seg(
+    "first rule pattern",
+    "A",
+    Target.resolve(pattern_target(host_id, 0), root),
+  );
+  check_seg(
+    "second rule pattern",
+    "B",
+    Target.resolve(pattern_target(host_id, 1), root),
+  );
+};
+
+let test_between_bounds = () => {
+  let (host_id, _, root) = mk_host();
+  check_seg(
+    "between rules",
+    "1 ",
+    Target.resolve(between_rules_target(host_id), root),
+  );
+};
+
+let test_nested_label_ignored = () => {
+  /* Direct NthTile(rule, 0) must pick the outer `|A=>`, not the nested
+   * `|nested=>` inside parentheses. */
+  let (host_id, _, root) = mk_host();
+  check_seg(
+    "direct first rule pattern",
+    "A",
+    Target.resolve(pattern_target(host_id, 0), root),
+  );
+};
+
+let test_missing_returns_none = () => {
+  let (host_id, _, root) = mk_host();
+  check(
+    bool,
+    "bad anchor",
+    true,
+    Target.resolve(Target.child(~anchor=Id.mk(), 0), root) == None,
+  );
+  check(
+    bool,
+    "bad child index",
+    true,
+    Target.resolve(Target.child(~anchor=host_id, 9), root) == None,
+  );
+  check(
+    bool,
+    "missing selector",
+    true,
+    Target.resolve(
+      Target.child(~anchor=host_id, 0)
+      |> Target.until(Target.Before(Target.NthTile(rule, 9))),
+      root,
+    )
+    == None,
+  );
+  check(
+    bool,
+    "reversed bounds",
+    true,
+    Target.resolve(
+      Target.child(~anchor=host_id, 0)
+      |> Target.from(Target.Before(Target.NthTile(rule, 1)))
+      |> Target.until(Target.Before(Target.NthTile(rule, 0))),
+      root,
+    )
+    == None,
+  );
+};
+
+let test_before_or_end_falls_back = () => {
+  /* BeforeOrEnd bounds a scrut-style prefix even when no rule tile
+   * exists yet (induction with zero cases): it falls back to the
+   * segment end instead of failing to resolve. */
+  let scrut_target' = (anchor: Id.t): Target.t =>
+    Target.child(~anchor, 0)
+    |> Target.until(Target.BeforeOrEnd(Target.NthTile(rule, 0)));
+  /* With rules present: identical to Before. */
+  let (host_id, _, root) = mk_host();
+  check_seg(
+    "with rules, same as Before",
+    "x (|nested=>0) ",
+    Target.resolve(scrut_target'(host_id), root),
+  );
+  /* With no rules: spans the whole child. */
+  let host_id = Id.mk();
+  let root = [
+    Piece.Tile(
+      mk_tile(
+        ~id=host_id,
+        ["induction", "end"],
+        [[space(), atom("x"), space()]],
+      ),
+    ),
+  ];
+  check_seg(
+    "no rules, whole child",
+    " x ",
+    Target.resolve(scrut_target'(host_id), root),
+  );
+  check(
+    bool,
+    "plain Before still fails with no rules",
+    true,
+    Target.resolve(scrut_target(host_id), root) == None,
+  );
+};
+
+let test_stable_under_inner_id_churn = () => {
+  let (host_id, scrut_id, root) = mk_host();
+  let target = scrut_target(host_id);
+  let before = Target.resolve(target, root);
+  /* Replace the scrutinee tile's id (and content) while keeping the host. */
+  let root' =
+    switch (root) {
+    | [Piece.Tile(host)] =>
+      let child =
+        switch (host.children) {
+        | [seg] =>
+          List.map(
+            ~f=
+              (p: Piece.t) =>
+                switch (p) {
+                | Piece.Tile(t) when t.id == scrut_id =>
+                  atom(~id=Id.mk(), "yz")
+                | p => p
+                },
+            seg,
+          )
+        | _ => fail("expected one child")
+        };
+      [
+        Piece.Tile({
+          ...host,
+          children: [child],
+        }),
+      ];
+    | _ => fail("expected host tile")
+    };
+  check_seg("before churn", "x (|nested=>0) ", before);
+  check_seg(
+    "after churn, same target",
+    "yz (|nested=>0) ",
+    Target.resolve(target, root'),
+  );
+};
+
+/* --- Trim --- */
+
+let test_trim_one_space_each_end = () => {
+  let seg = [space(), atom("x"), space(), atom("y"), space()];
+  let trimmed = SubEditor.trim_separators(seg);
+  check(string, "trim spaces", "x y", seg_string(trimmed));
+};
+
+let test_trim_linebreak_and_indent = () => {
+  /* Leading: linebreak + indent. Trailing: linebreak (no spaces between
+   * content and the trailing linebreak — those would be kept as user
+   * whitespace). */
+  let seg = [linebreak(), space(), space(), atom("x"), linebreak()];
+  let trimmed = SubEditor.trim_separators(seg);
+  check(string, "trim linebreak+indent", "x", seg_string(trimmed));
+};
+
+let test_trim_keeps_user_mid_whitespace = () => {
+  /* Two spaces after x: first is host separator (stripped), second is
+   * the user's mid-typing space and must remain. */
+  let seg = [space(), atom("x"), space(), space()];
+  let trimmed = SubEditor.trim_separators(seg);
+  check(string, "keep mid-typing space", "x ", seg_string(trimmed));
+};
+
+/* --- Confinement via real editor --- */
+
+let caret_char = "¦";
+
+let string_to_ltr_actions = (s: string): list(Action.t) =>
+  s |> Token.to_list |> List.map(~f=c => Action.Insert(c));
+
+let mv_l = (n: int): list(Action.t) =>
+  List.init(n, ~f=_ => Action.Move(Local(Left, ByChar)));
+
+let perform_zip = (zip: Zipper.t, actions: list(Action.t)): Zipper.t => {
+  let go = (a: Action.t, z: Zipper.t) =>
+    Perform.go(
+      ~settings=CoreSettings.off,
+      ~statics=CachedStatics.empty,
+      ~syntax=CachedSyntax.init(z),
+      ~root=Exp,
+      a,
+      {
+        zipper: z,
+        col_target: None,
+      },
+    );
+  List.fold_left(
+    ~f=
+      (z, a) =>
+        switch (go(a, z)) {
+        | Ok(z) => z
+        | Error(err) =>
+          fail("Failed on action: " ++ Action.Failure.show(err))
+        },
+    ~init=zip,
+    actions,
+  );
+};
+
+let zipper_with_caret = (init: string): Zipper.t => {
+  let rec split = (before, rest) =>
+    switch (rest) {
+    | [] => fail("No caret in: " ++ init)
+    | [hd, ...tl] =>
+      hd == caret_char
+        ? (List.rev(before), tl) : split([hd, ...before], tl)
+    };
+  let (before, after) = split([], Token.to_list(init));
+  let s = Token.of_list(before @ after);
+  perform_zip(
+    Zipper.init(),
+    string_to_ltr_actions(s) @ mv_l(List.length(after)),
+  );
+};
+
+let find_tile_by_label = (label: Label.t, seg: Segment.t): option(Base.tile) => {
+  let rec go = (seg: Segment.t): option(Base.tile) =>
+    List.fold_left(
+      ~f=
+        (found, p: Piece.t) =>
+          switch (found) {
+          | Some(_) => found
+          | None =>
+            switch (p) {
+            | Piece.Tile(t) =>
+              Tile.label(t) == label
+                ? Some(t)
+                : List.fold_left(
+                    ~f=(found, child) => found == None ? go(child) : found,
+                    ~init=None,
+                    t.children,
+                  )
+            | _ => None
+            }
+          },
+      ~init=None,
+      seg,
+    );
+  go(seg);
+};
+
+let case_editor = (with_caret: string): (Editor.Model.t, Id.t) => {
+  let z = zipper_with_caret(with_caret);
+  let ed = Editor.Model.mk(z, ~root=Exp);
+  switch (
+    find_tile_by_label(["case", "end"], CachedSyntax.segment(ed.syntax))
+  ) {
+  | None => fail("no case tile")
+  | Some(t) => (ed, t.id)
+  };
+};
+
+let test_mk_scrut_from_case = () => {
+  let (ed, case_id) = case_editor("case x | A => 1 end¦");
+  let target = scrut_target(case_id);
+  switch (SubEditor.mk(ed, ~target)) {
+  | None => fail("mk returned None")
+  | Some(sub) =>
+    check(string, "mk scrut segment", "x", seg_string(sub.splice.segment))
+  };
+};
+
+let test_confine_rejects_edge_delete = () => {
+  let (ed, case_id) = case_editor("case ¦x | A => 1 end");
+  let target = scrut_target(case_id);
+  check(
+    bool,
+    "Destruct(Left) at left edge rejected",
+    true,
+    SubEditor.confine_pre(
+      ~target,
+      ~action=Destruct(Local(Left, ByChar)),
+      ed,
+    )
+    == None,
+  );
+  let (ed_r, case_id_r) = case_editor("case x¦ | A => 1 end");
+  let target_r = scrut_target(case_id_r);
+  check(
+    bool,
+    "Destruct(Right) at right edge rejected",
+    true,
+    SubEditor.confine_pre(
+      ~target=target_r,
+      ~action=Destruct(Local(Right, ByChar)),
+      ed_r,
+    )
+    == None,
+  );
+};
+
+/* Inside a splice that is one bracketed tile, the caret beside a bracket
+ * is not at the splice's edge, though the bracket has the splice's id. */
+let test_confine_allows_delete_beside_inner_bracket = () => {
+  let (ed, case_id) = case_editor("case [xyz¦] | A => 1 end");
+  check(
+    bool,
+    "Destruct(Left) before `]` allowed",
+    true,
+    SubEditor.confine_pre(
+      ~target=scrut_target(case_id),
+      ~action=Destruct(Local(Left, ByChar)),
+      ed,
+    )
+    |> Option.is_some,
+  );
+  let (ed_r, case_id_r) = case_editor("case [¦xyz] | A => 1 end");
+  check(
+    bool,
+    "Destruct(Right) after `[` allowed",
+    true,
+    SubEditor.confine_pre(
+      ~target=scrut_target(case_id_r),
+      ~action=Destruct(Local(Right, ByChar)),
+      ed_r,
+    )
+    |> Option.is_some,
+  );
+};
+
+let test_confine_rejects_edit_outside = () => {
+  /* Caret on the rule separator — outside the scrut splice. */
+  let (ed, case_id) = case_editor("case x ¦| A => 1 end");
+  let target = scrut_target(case_id);
+  check(
+    bool,
+    "Insert outside splice rejected",
+    true,
+    SubEditor.confine_pre(~target, ~action=Insert("z"), ed) == None,
+  );
+};
+
+let test_confine_allows_edit_inside = () => {
+  let (ed, case_id) = case_editor("case ¦x | A => 1 end");
+  let target = scrut_target(case_id);
+  check(
+    bool,
+    "Insert inside splice allowed",
+    true,
+    Option.is_some(SubEditor.confine_pre(~target, ~action=Insert("z"), ed)),
+  );
+};
+
+let tests = (
+  "SubEditor",
+  [
+    test_case("resolve whole child", `Quick, test_whole_child),
+    test_case(
+      "resolve prefix until first rule",
+      `Quick,
+      test_prefix_until_first_rule,
+    ),
+    test_case("resolve nth rule pattern", `Quick, test_nth_rule_pattern),
+    test_case("resolve between bounds", `Quick, test_between_bounds),
+    test_case(
+      "nested matching labels ignored",
+      `Quick,
+      test_nested_label_ignored,
+    ),
+    test_case(
+      "malformed targets return None",
+      `Quick,
+      test_missing_returns_none,
+    ),
+    test_case(
+      "BeforeOrEnd falls back to end",
+      `Quick,
+      test_before_or_end_falls_back,
+    ),
+    test_case(
+      "stable under inner id churn",
+      `Quick,
+      test_stable_under_inner_id_churn,
+    ),
+    test_case(
+      "trim one space each end",
+      `Quick,
+      test_trim_one_space_each_end,
+    ),
+    test_case(
+      "trim linebreak and indent",
+      `Quick,
+      test_trim_linebreak_and_indent,
+    ),
+    test_case(
+      "trim keeps user mid whitespace",
+      `Quick,
+      test_trim_keeps_user_mid_whitespace,
+    ),
+    test_case("mk scrut from case", `Quick, test_mk_scrut_from_case),
+    test_case(
+      "confine rejects edge delete",
+      `Quick,
+      test_confine_rejects_edge_delete,
+    ),
+    test_case(
+      "confine allows delete beside a bracket inside the splice",
+      `Quick,
+      test_confine_allows_delete_beside_inner_bracket,
+    ),
+    test_case(
+      "confine rejects edit outside",
+      `Quick,
+      test_confine_rejects_edit_outside,
+    ),
+    test_case(
+      "confine allows edit inside",
+      `Quick,
+      test_confine_allows_edit_inside,
+    ),
+  ],
+);
```

</details>

`CodeEditable` renders a sub-editor by swapping in the splice's segment and layout. Its edits arrive as `PerformConfined`. They are checked in `update` against the live zipper, since view-level key guards close over a stale zipper during fast typing. An edit outside the splice, or a caret move out of it, is dropped. The splice has no context menu, edge scrolling or projectors, and a triple-click selects a term rather than the host's line.

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -13,6 +13,14 @@ module Update = {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
     | Perform(Action.t)
+    /* Perform, confined to the region described by the given target.
+     * Emitted by sub-editor views (see SubEditor.re): the action is
+     * vetted in `update` against the live zipper — rejected if it would
+     * edit outside the splice, delete the host syntax at the splice's
+     * edges, or move the caret out of the splice. View-level key guards
+     * can't enforce this: they close over the render-time zipper, which
+     * is stale during keystroke bursts. */
+    | PerformConfined(SubEditor.Target.t, Action.t)
     | TAB
     | ContextMenu(ContextMenu.Model.action)
     | DebugConsole(string);
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -91,6 +99,15 @@ module Update = {
         ? Animation.request([Animation.Actions.move("caret")]) : ();
 
       perform(action, model);
+    | PerformConfined(target, action) =>
+      switch (SubEditor.confine_pre(~target, ~action, model.editor)) {
+      | None => model |> Updated.return_quiet
+      | Some(sub) =>
+        let updated = perform(action, model);
+        Action.is_edit(action)
+        || SubEditor.caret_in_splice(sub, updated.model.editor.state.zipper)
+          ? updated : model |> Updated.return_quiet;
+      }
     | DebugConsole(key) =>
       DebugConsole.print(~settings, model, key);
       model |> Updated.return_quiet;
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -139,6 +156,17 @@ module Update = {
   let calculate = CodeWithStatics.Update.calculate;
 };
 
+/* A capability handle on an editor, passed down to views that render
+ * sub-editors (see SubEditor.re): the current model to render splices
+ * from, and an inject that routes editor actions back to the editor's
+ * update. */
+module Channel = {
+  type t = {
+    model: Model.t,
+    inject: Update.t => Ui_effect.t(unit),
+  };
+};
+
 module Selection = {
   open Cursor;
 
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · `CodeEditable.View.Sub`: the splice's model, keys and pointer translation.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="`CodeEditable.View.Sub`: the splice's model, keys and pointer translation." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -529,6 +557,107 @@ module View = {
     );
   };
 
+  /* A sub-editor is an inline window onto the main editor (see
+   * SubEditor.re): it renders the main editor's model laid out from the
+   * splice, while the zipper, statics and history stay the main editor's,
+   * so an edit in either view edits the same segment.
+   *
+   * It has none of the main editor's buffer-wide features, which place
+   * things by the whole buffer's measurements: no context menu,
+   * refractors, projectors or edge scrolling. Edits stay in the splice:
+   * actions are confined there, keys that would move the caret out do
+   * nothing, pointer positions are translated into the main editor's
+   * coordinates, and triple-click selects a term, not the host line. */
+  module Sub = {
+    let model = (sub: SubEditor.t, model: Model.t): Model.t => {
+      ...model,
+      editor: {
+        ...model.editor,
+        syntax: {
+          ...model.editor.syntax,
+          segment: sub.splice.segment,
+          measured: sub.splice.measured,
+          projector_list: sub.splice.projector_list,
+        },
+      },
+    };
+
+    /* Every pointer, keyboard and clipboard path emits ordinary actions;
+     * confining them here means none has to remember to. TAB, which
+     * jumps between holes anywhere in the buffer, does nothing. */
+    let confine =
+        (
+          sub: SubEditor.t,
+          inject: Update.t => Ui_effect.t(unit),
+          a: Update.t,
+        ) =>
+      switch (a) {
+      | Perform(action) => inject(PerformConfined(sub.target, action))
+      | TAB => Ui_effect.Ignore
+      | a => inject(a)
+      };
+
+    /* Caret and selection only, and only while the caret is in the
+     * splice: the splice's measurements can't place anything outside it.
+     * Each is guarded on its own, since both can raise on pieces just
+     * outside the splice and a failing selection mustn't take the caret
+     * with it. */
+    let decos = (~globals: Globals.t, sub: SubEditor.t, model: Model.t) => {
+      let z = model.editor.state.zipper;
+      let measured = CachedSyntax.measured(model.editor.syntax);
+      switch (
+        SubEditor.caret_in_splice(sub, z)
+          ? SubEditor.caret_point(sub, z) : None
+      ) {
+      | Some(origin) =>
+        let caret =
+          switch (
+            CaretDec.view(
+              ~measured,
+              ~font_metrics=globals.font_metrics,
+              ~origin,
+              z,
+            )
+          ) {
+          | exception _ => []
+          | caret => [caret]
+          };
+        let selection =
+          switch (
+            Highlight.selection(
+              ~measured,
+              ~shape_map=model.editor.syntax.shape_map,
+              ~font_metrics=globals.font_metrics,
+              z,
+            )
+          ) {
+          | exception _ => []
+          | selection => [selection]
+          };
+        caret @ selection;
+      | None => []
+      };
+    };
+
+    /* Keys whose main-editor meaning would take the caret out of the
+     * splice: vertical and line-wise moves, and select-all. The guard is
+     * for the user's sake; `PerformConfined` is what enforces it. */
+    let leaves_splice = (key: Key.t): bool =>
+      switch (key) {
+      | {
+          key:
+            D(
+              "ArrowUp" | "ArrowDown" | "Home" | "End" | "PageUp" | "PageDown",
+            ),
+          _,
+        }
+      | {key: D("a" | "A"), sys: Mac, meta: Down, ctrl: Up, alt: Up, _}
+      | {key: D("a" | "A"), sys: PC, meta: Up, ctrl: Down, alt: Up, _} =>
+        true
+      | _ => false
+      };
+  };
+
   let view =
       (
         ~globals: Globals.t,
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · `view` takes an optional sub-editor and host keys.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="`view` takes an optional sub-editor and host keys." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -543,14 +672,29 @@ module View = {
         ~show_active_eval: bool=false,
         ~proof_map: Language.ProofMap.t=Language.ProofMap.empty,
         ~expand_selection=?,
+        ~sub_editor: option(SubEditor.t)=None,
+        /* The host's own keys, which win over the editor's. */
+        ~keys: Key.t => option(Ui_effect.t(unit))=_ => None,
         model: Model.t,
       ) => {
+    let is_sub = Option.is_some(sub_editor);
+    let model =
+      switch (sub_editor) {
+      | Some(sub) => Sub.model(sub, model)
+      | None => model
+      };
+
     let selected = EditMode.is_active(edit_mode);
-    let inject =
+    let inject_raw =
       switch (edit_mode) {
       | ReadOnly => (_ => Ui_effect.Ignore)
       | Editable({inject, _}) => inject
       };
+    let inject =
+      switch (sub_editor) {
+      | Some(sub) => Sub.confine(sub, inject_raw)
+      | None => inject_raw
+      };
     let escape =
       switch (edit_mode) {
       | ReadOnly => (_ => Ui_effect.Ignore)
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · The context menu and other buffer-wide features are off in a sub-editor.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="The context menu and other buffer-wide features are off in a sub-editor." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -628,129 +772,142 @@ module View = {
       };
     /* Sync document-level listeners (click-outside + keyboard) for the
      * context menu. Keys are dispatched at capture phase so the editor's
-     * window-level handler doesn't see them while the menu is open. */
-    ContextMenuListener.sync(
-      ~menu_open=selected && Model.context_menu_is_open(model),
-      ~on_close=() => inject(ContextMenu(ContextMenu.Model.Close)),
-      ~handle_key=
-        key_str =>
-          ContextMenu.WithContext.handle_listener_key(
-            ~info_map=model.statics.info_map,
-            ~elaborated=model.statics.elaborated,
-            ~zipper=model.editor.state.zipper,
-            ~dispatch_menu=a => inject(ContextMenu(a)),
-            ~dispatch_action=perform_from_menu,
-            model.context_menu,
-            key_str,
-          ),
-      (),
-    );
+     * window-level handler doesn't see them while the menu is open. The
+     * listener registry is a singleton, the main editor's. */
+    if (!is_sub) {
+      ContextMenuListener.sync(
+        ~menu_open=selected && Model.context_menu_is_open(model),
+        ~on_close=() => inject(ContextMenu(ContextMenu.Model.Close)),
+        ~handle_key=
+          key_str =>
+            ContextMenu.WithContext.handle_listener_key(
+              ~info_map=model.statics.info_map,
+              ~elaborated=model.statics.elaborated,
+              ~zipper=model.editor.state.zipper,
+              ~dispatch_menu=a => inject(ContextMenu(a)),
+              ~dispatch_action=perform_from_menu,
+              model.context_menu,
+              key_str,
+            ),
+        (),
+      );
+    };
     let edit_decos =
-      selected
-        ? deco(
-            ~expand_selection?,
-            ~syntax=model.editor.syntax,
-            ~info_map=model.statics.info_map,
-            ~globals,
-            ~on_apply=
-              Some(id => inject(Perform(ApplyCompletion(One(id))))),
-            model.editor.state.zipper,
-          )
-          @ [
-            Arms.Refractors.all(
-              ~font_metrics=globals.font_metrics,
+      switch (sub_editor) {
+      | Some(sub) => selected ? Sub.decos(~globals, sub, model) : []
+      | None =>
+        selected
+          ? deco(
+              ~expand_selection?,
               ~syntax=model.editor.syntax,
-              ~completion=Arms.lazy_completion(model.editor.state.zipper),
+              ~info_map=model.statics.info_map,
+              ~globals,
+              ~on_apply=
+                Some(id => inject(Perform(ApplyCompletion(One(id))))),
               model.editor.state.zipper,
-            ),
-          ]
-          @ (
-            switch (model.context_menu) {
-            | Some(_) => [
-                /* Backdrop for scroll-close. Click handling is done via
-                   ContextMenuListener's document-level event listener. */
-                Node.div(
-                  ~attrs=[
-                    Attr.classes(["context-menu-backdrop"]),
-                    Attr.on_wheel(_ =>
-                      inject(ContextMenu(ContextMenu.Model.Close))
-                    ),
-                  ],
-                  [],
-                ),
-                ContextMenu.view(
-                  ~inject=perform_from_menu,
-                  ~inject_menu=a => inject(ContextMenu(a)),
-                  ~syntax=model.editor.syntax,
-                  ~info_map=model.statics.info_map,
-                  ~elaborated=model.statics.elaborated,
-                  ~font_metrics=globals.font_metrics,
-                  ~model=model.context_menu,
-                  model.editor.state.zipper,
-                ),
-              ]
-            | None => []
-            }
-          )
-        : [];
+            )
+            @ [
+              Arms.Refractors.all(
+                ~font_metrics=globals.font_metrics,
+                ~syntax=model.editor.syntax,
+                ~completion=Arms.lazy_completion(model.editor.state.zipper),
+                model.editor.state.zipper,
+              ),
+            ]
+            @ (
+              switch (model.context_menu) {
+              | Some(_) => [
+                  /* Backdrop for scroll-close. Click handling is done via
+                     ContextMenuListener's document-level event listener. */
+                  Node.div(
+                    ~attrs=[
+                      Attr.classes(["context-menu-backdrop"]),
+                      Attr.on_wheel(_ =>
+                        inject(ContextMenu(ContextMenu.Model.Close))
+                      ),
+                    ],
+                    [],
+                  ),
+                  ContextMenu.view(
+                    ~inject=perform_from_menu,
+                    ~inject_menu=a => inject(ContextMenu(a)),
+                    ~syntax=model.editor.syntax,
+                    ~info_map=model.statics.info_map,
+                    ~elaborated=model.statics.elaborated,
+                    ~font_metrics=globals.font_metrics,
+                    ~model=model.context_menu,
+                    model.editor.state.zipper,
+                  ),
+                ]
+              | None => []
+              }
+            )
+          : []
+      };
     let zipper = model.editor.state.zipper;
     /* never cull a cell that opted out (the range is measured on another
        cell), and cull only in auto-probe mode, else a stale range could hide
        manual probes */
     let visible =
       cull && globals.settings.autoprobe_mode != Haz3lcore.AutoProbe.Off
         ? globals.visible_rows : None;
-    let refractor_data =
-      RefractorView.mk_data(
-        ~refractors=
-          Id.Map.union(
-            (_, _, b) => Some(b),
-            zipper.refractors.manuals |> Id.Map.of_list,
-            zipper.refractors.multis.ephemerals,
-          ),
-        ~syntax=model.editor.syntax,
-        ~indicated=Indicated.for_decoration(zipper),
-        ~statics=model.statics.info_map,
-        ~dynamics,
-        ~sample_focus=zipper.refractors.sample_focus,
-        ~editor_active=selected,
-        ~visible?,
-        ~refractor_rows=model.editor.syntax.refractor_rows,
-        (),
-      );
     let refractors_model =
-      RefractorView.all(
-        x => inject(Perform(x)),
-        signal(MakeActive),
-        globals.font_metrics,
-        ~core_settings=globals.settings.core,
-        ~visible?,
-        ~refractor_rows=model.editor.syntax.refractor_rows,
-        refractor_data,
-        List.map(~f=fst, zipper.refractors.manuals)
-        @ List.map(
-            ~f=fst,
-            Id.Map.to_list(zipper.refractors.multis.ephemerals),
-          ),
-      );
+      if (is_sub) {
+        [];
+      } else {
+        let refractor_data =
+          RefractorView.mk_data(
+            ~refractors=
+              Id.Map.union(
+                (_, _, b) => Some(b),
+                zipper.refractors.manuals |> Id.Map.of_list,
+                zipper.refractors.multis.ephemerals,
+              ),
+            ~syntax=model.editor.syntax,
+            ~indicated=Indicated.for_decoration(zipper),
+            ~statics=model.statics.info_map,
+            ~dynamics,
+            ~sample_focus=zipper.refractors.sample_focus,
+            ~editor_active=selected,
+            ~visible?,
+            ~refractor_rows=model.editor.syntax.refractor_rows,
+            (),
+          );
+        RefractorView.all(
+          x => inject(Perform(x)),
+          signal(MakeActive),
+          globals.font_metrics,
+          ~core_settings=globals.settings.core,
+          ~visible?,
+          ~refractor_rows=model.editor.syntax.refractor_rows,
+          refractor_data,
+          List.map(~f=fst, zipper.refractors.manuals)
+          @ List.map(
+              ~f=fst,
+              Id.Map.to_list(zipper.refractors.multis.ephemerals),
+            ),
+        );
+      };
     let projectors =
-      ProjectorView.all(
-        x => inject(Perform(x)),
-        signal(MakeActive),
-        globals.font_metrics,
-        ~core_settings=globals.settings.core,
-        ~visible?,
-        ProjectorView.Model.mk(
-          ~syntax=model.editor.syntax,
-          ~indicated=Indicated.for_decoration(zipper),
-          ~statics=model.statics.info_map,
-          ~dynamics,
-          ~sample_focus=zipper.refractors.sample_focus,
-          ~editor_active=selected,
-          ~elaborated=Some(model.statics.elaborated),
-        ),
-        model.editor.syntax.projector_list,
-      );
+      is_sub
+        ? []
+        : ProjectorView.all(
+            x => inject(Perform(x)),
+            signal(MakeActive),
+            globals.font_metrics,
+            ~core_settings=globals.settings.core,
+            ~visible?,
+            ProjectorView.Model.mk(
+              ~syntax=model.editor.syntax,
+              ~indicated=Indicated.for_decoration(zipper),
+              ~statics=model.statics.info_map,
+              ~dynamics,
+              ~sample_focus=zipper.refractors.sample_focus,
+              ~editor_active=selected,
+              ~elaborated=Some(model.statics.elaborated),
+            ),
+            model.editor.syntax.projector_list,
+          );
     ProjectorView.ViewCache.log_frame();
     /* The nut-menu setting paints ReusePass predictions (frozen tint). Pending
      * evaluation highlights are transient progress feedback, so keep them on
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · Pointer positions are translated into the main editor's coordinates.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="Pointer positions are translated into the main editor's coordinates." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -793,12 +950,18 @@ module View = {
         model,
       );
 
-    let loc = (e: Pointer.Event.t) =>
-      FontMetrics.get_goal(
-        ~font_metrics=globals.font_metrics,
-        container_target(e.current_target),
-        e.loc,
-      );
+    let loc = (e: Pointer.Event.t) => {
+      let raw =
+        FontMetrics.get_goal(
+          ~font_metrics=globals.font_metrics,
+          container_target(e.current_target),
+          e.loc,
+        );
+      switch (sub_editor) {
+      | Some(sub) => SubEditor.translate_goal(sub, raw)
+      | None => raw
+      };
+    };
 
     /* Pointer modifier → optional chunkiness override for
      * Select(Resize(Point(...))). Alt on Mac / Ctrl on PC swaps to the
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -909,7 +1072,7 @@ module View = {
             inject(Perform(Move(Point(loc(mouse), None)))),
           ]);
         | 2 => inject(Perform(Select(Smart(2))))
-        | 3 => inject(Perform(Select(Smart(3))))
+        | 3 => inject(Perform(Select(Smart(is_sub ? 2 : 3))))
         | _ => failwith("THEN PERISH")
         };
       | _ => Effect.Ignore
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · No edge scrolling in a sub-editor.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="No edge scrolling in a sub-editor." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -957,24 +1120,26 @@ module View = {
           /* Snapshot at mousemove time so edge-scroll fires with the
            * same chunkiness mode the user had selected. */
           let chunk_override = drag_chunkiness_override(pointer);
-          EdgeScroll.update(
-            ~container,
-            ~client_x=float_of_int(pointer.loc.col),
-            ~client_y=float_of_int(pointer.loc.row),
-            ~on_scroll=() => {
-              let goal =
-                FontMetrics.get_goal(
-                  ~font_metrics=globals.font_metrics,
-                  container,
-                  pixel_loc,
+          if (!is_sub) {
+            EdgeScroll.update(
+              ~container,
+              ~client_x=float_of_int(pointer.loc.col),
+              ~client_y=float_of_int(pointer.loc.row),
+              ~on_scroll=() => {
+                let goal =
+                  FontMetrics.get_goal(
+                    ~font_metrics=globals.font_metrics,
+                    container,
+                    pixel_loc,
+                  );
+                Bonsai.Effect.Expert.handle(
+                  inject(
+                    Perform(Select(Resize(Point(goal, chunk_override)))),
+                  ),
                 );
-              Bonsai.Effect.Expert.handle(
-                inject(
-                  Perform(Select(Resize(Point(goal, chunk_override)))),
-                ),
-              );
-            },
-          );
+              },
+            );
+          };
           inject(
             Perform(Select(Resize(Point(current_loc, chunk_override)))),
           );
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · The caret escapes at the splice's edges, not the buffer's.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="The caret escapes at the splice's edges, not the buffer's." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -991,9 +1156,24 @@ module View = {
         Attr.empty;
       } else {
         let z = model.editor.state.zipper;
-        /* Key.listener (not Key.handler): handler adds its own tabindex(0),
-           duplicating this div's tabindex — vdom warns every render */
-        Key.listener(~f=key => {
+        /* The edges the caret escapes at: the buffer's, or the splice's. */
+        let is_at_left = () =>
+          switch (sub_editor) {
+          | Some(sub) => SubEditor.caret_at_left(sub, z)
+          | None =>
+            z.caret == Outer
+            && z.relatives.ancestors == []
+            && fst(Siblings.neighbors(z.relatives.siblings)) == None
+          };
+        let is_at_right = () =>
+          switch (sub_editor) {
+          | Some(sub) => SubEditor.caret_at_right(sub, z)
+          | None =>
+            z.caret == Outer
+            && z.relatives.ancestors == []
+            && snd(Siblings.neighbors(z.relatives.siblings)) == None
+          };
+        let editor_keys = (key: Key.t) => {
           /* 1. Check for arrow key escape at boundaries FIRST.
            *    Keyboard.handle_key_event always returns Some for arrows,
            *    so boundary escape must be checked before delegation. */
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -1006,12 +1186,7 @@ module View = {
               alt: Up,
               _,
             }
-              when
-                z.caret == Outer
-                && z.relatives.ancestors == []
-                && Option.is_none(
-                     fst(Siblings.neighbors(z.relatives.siblings)),
-                   ) =>
+              when is_at_left() =>
             Effect.Many([Effect.Prevent_default, escape(Left)])
           | {
               key: D("ArrowRight" | "ArrowDown"),
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -1021,13 +1196,9 @@ module View = {
               alt: Up,
               _,
             }
-              when
-                z.caret == Outer
-                && z.relatives.ancestors == []
-                && Option.is_none(
-                     snd(Siblings.neighbors(z.relatives.siblings)),
-                   ) =>
+              when is_at_right() =>
             Effect.Many([Effect.Prevent_default, escape(Right)])
+          | _ when is_sub && Sub.leaves_splice(key) => Effect.Prevent_default
           /* 2. Cmd/Ctrl + C/X/V, via the clipboard helpers above. */
           | {
               key: D("c" | "C"),
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · Host keys win over the editor's.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="Host keys win over the editor's." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -1111,8 +1282,21 @@ module View = {
               ])
             | None => Effect.Ignore
             }
+          };
+        };
+        /* Key.listener (not Key.handler): handler adds its own tabindex(0),
+           duplicating this div's tabindex — vdom warns every render */
+        Key.listener(~f=key =>
+          switch (keys(key)) {
+          | Some(effect) =>
+            Effect.Many([
+              Effect.Prevent_default,
+              Effect.Stop_propagation,
+              effect,
+            ])
+          | None => editor_keys(key)
           }
-        });
+        );
       };
     Node.div(
       ~attrs=[
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeEditable.re</code> · `view_sub`, a sub-editor onto the main editor.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" summary="`view_sub`, a sub-editor onto the main editor." baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -1160,4 +1344,30 @@ module View = {
         : [code_view],
     );
   };
+
+  /* A sub-editor onto the main editor behind `channel`. */
+  let view_sub =
+      (
+        ~globals: Globals.t,
+        ~channel: Channel.t,
+        ~take_focus: Ui_effect.t(unit),
+        ~focused: bool,
+        sub: SubEditor.t,
+      ) =>
+    view(
+      ~globals,
+      ~signal=
+        fun
+        | MakeActive => take_focus,
+      ~edit_mode=
+        EditMode.Editable({
+          inject: channel.inject,
+          escape: _ => Ui_effect.Ignore,
+          take_focus: _ => Ui_effect.Ignore,
+          focus: focused ? Some() : None,
+        }),
+      ~dynamics=Language.Dynamics.Map.empty,
+      ~sub_editor=Some(sub),
+      channel.model,
+    );
 };
```

</details>

<details open>
<summary><code>src/web/app/editors/code/CodeSelectable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeSelectable.re" baseBlob="8461033d418edd58dc2c39abb34a4dbb6471a870" -->

```diff
@@ -47,6 +47,7 @@ module Update = {
         Introduce |
         ToggleLineComment,
       )
+    | PerformConfined(_, _)
     | DebugConsole(_)
     | ContextMenu(_)
     | TAB => None;
```

</details>

## The write box

`StepperPicker` is everything the write box offers and writes, as pure functions of a row's goal, its scope and the selection. It covers the `step`s on offer, what Tab takes, and the proof terms and patches each choice writes. `StepSearch` searches breadth-first for the fewest steps from a goal to the goal the user typed. It only acts inside the smallest part of the goal that differs, and checks each candidate with the checker. It runs in slices, so a slow check holds up typing for one candidate at most.

<details open>
<summary><code>src/web/app/editors/stepper/StepperPicker.re</code> · StepperPicker.re: what the write box offers and writes.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepperPicker.re" highlights="new:64-109" summary="StepperPicker.re: what the write box offers and writes." baseBlob="a6d9b3b38b38f9709beb9c6f43fe2086ff31c885" -->

```diff
@@ -0,0 +1,948 @@
+open Util;
+open Language;
+open Haz3lcore;
+open Poly;
+
+/* What the write box offers and writes: the steps a row's goal can take,
+ * what Tab takes, the strategies, and the proof terms and patches they
+ * write. Everything here is a pure function of the row's goal, its scope
+ * and the selection, so it can be tested without the UI. */
+
+// Proof Terms
+
+/* The proof terms the stepper writes. */
+module Terms = {
+  /* An expression sliced from a row's goal, made fit to write into the
+   * proof. Its tile ids already occur in the rendered theorem, so they
+   * are freshened (a duplicate id breaks `Highlight.of_tile`). It may
+   * hold closures the evaluator substituted in, which have no surface
+   * syntax, so their environments are inlined. */
+  let embed_exp = (e: Exp.t): Exp.t =>
+    e |> Substitution.in_exp(Environment.empty) |> Exp.replace_all_ids;
+
+  let axiom_step =
+      (~direction: Direction.t, ~equality: string): TermBase.Proof.term =>
+    AxiomStep({
+      direction,
+      equality: Exp.fresh(Var(equality)),
+      instantiation: None,
+    });
+
+  /* `from <selector> do <step> end`, selecting the match of `selector`
+   * with 0-based `index`. */
+  let focus =
+      (~selector: Exp.t, ~index: int, step: Proof.t): TermBase.Proof.term =>
+    Focus({
+      ordinal: index == 0 ? None : Some(IdTagged.fresh(index + 1)),
+      selector: embed_exp(selector),
+      body: step,
+    });
+
+  /* The wrapping forms start with a hole for a body, so inserting one
+   * never discards proof text: the hole it replaces reappears inside the
+   * new scope. Because `;` prints flat, inserting one before a step
+   * reparses with that step and the rest of the chain inside the new
+   * scope, which is the intended reading. */
+  /* The id of a form's argument, child 0 of its tile. `embed_exp`
+   * freshens ids, so a caller can only read this back off the term. The
+   * printer stamps it onto the argument's pieces, so it is also where the
+   * caret lands to type into a freshly inserted form. */
+  let rec arg_id = (t: TermBase.Proof.term): option(Id.t) =>
+    switch (t) {
+    | Parens(inner) => arg_id(inner.term)
+    | Forall(p, _) => Some(Pat.rep_id(p))
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_)
+    | Seq(_, _)
+    | AxiomStep(_)
+    | EvalStep
+    | Focus(_) => None
+    };
+};
+
+/* Edits to the proof syntax, the only way the stepper changes a proof. */
+module Patches = {
+  type patch = EditorTransform.patch;
+
+  /* Where a step picked on `row` goes: in place of a hole, before a
+   * step, or after the chain's last step. A hole is replaced rather than
+   * extended: it stands for "the proof continues here", not for a step of
+   * its own. */
+  let write = (row: StepperRows.t, step: Proof.t): patch =>
+    switch (row.kind) {
+    | Hole =>
+      EditorTransform.mk_proof_patch(~target_id=Proof.rep_id(row.step), step)
+    /* `Seq(new, before)` nests left inside the enclosing chain until the
+     * reparse flattens it. */
+    | Step(_) =>
+      EditorTransform.mk_proof_patch(
+        ~target_id=Proof.rep_id(row.step),
+        Proof.fresh(Seq(step, row.step)),
+      )
+    | End =>
+      EditorTransform.mk_proof_patch(
+        ~target_id=Proof.rep_id(row.step),
+        Proof.fresh(Seq(row.step, step)),
+      )
+    };
+
+  /* Splices the step out of its chain, `;` and all, or leaves a hole
+   * when it is the whole proof, so the text reads as if the step had
+   * never been written. */
+  let remove = (step: Proof.t): patch =>
+    EditorTransform.mk_proof_remove_patch(~target_id=Proof.rep_id(step));
+
+  /* Adds `step` to the end of a focus's steps, given its body. A body
+   * that is still a hole is replaced. */
+  let join = (body: Proof.t, step: Proof.t): patch =>
+    EditorTransform.mk_proof_patch(
+      ~target_id=Proof.rep_id(body),
+      switch (StepperRows.unparen(body).term) {
+      | EmptyHole => step
+      | _ => Proof.fresh(Seq(body, step))
+      },
+    );
+};
+
+// Goals
+
+/* The node with `id` and the nodes enclosing it, nearest first. */
+let rec self_and_ancestors = (id, e: Exp.t): option(list(Exp.t)) =>
+  Id.equal(Exp.rep_id(e), id)
+    ? Some([e])
+    : Occurrence.children(e)
+      |> List.find_map(~f=self_and_ancestors(id))
+      |> Option.map(~f=path => path @ [e]);
+
+/* The `step`s the stepper offers. The checker's `step` passes
+ * through `VarLookup`s silently (Evaluator.Proofs.advance_hidden), and
+ * then takes a step only at the root of its goal, so a step can't always
+ * be written at its own node: in `all_lists(xs) == true` the only step is
+ * the lookup of `all_lists`. Each step is offered as the step the checker
+ * takes at the nearest node around it where it takes one, here
+ * `all_lists(xs)`, and that node is the step's source. */
+module EvalSteps = {
+  /* Past this many silent steps nothing is offered, so a goal whose
+   * hidden steps diverge can't hang the stepper. */
+  let max_silent_steps = 64;
+
+  let checker_step = (~env, e: Exp.t): option(EvaluatorStep.step) => {
+    open OptUtil.Syntax;
+    let* (_, e) =
+      Evaluator.Proofs.advance_hidden(~max_steps=max_silent_steps, ~env, e);
+    switch (EvaluatorStep.get_status(~settings=CoreSettings.on, e, env)) {
+    | AvailableSteps(steps) => List.find(~f=EvaluatorStep.is_at_root, steps)
+    | AutoStep(_) => None
+    };
+  };
+
+  /* Whether the checker's `step` on `node` leaves a `case` that picks no
+   * arm and has no step left to take, as `len(xs)`'s does for an unknown
+   * `xs`: the step only writes out the function's cases. A `case` whose
+   * scrutinee can still step may yet pick one. */
+  let leaves_unpicked_case = (~env, node: Exp.t): bool =>
+    switch (Evaluator.Proofs.step(~env, ~at=Root, node)) {
+    | Some({ProofCheck.outgoing, _}) =>
+      switch (Exp.term_of(ProofSyntax.unwrap(outgoing))) {
+      | Match(_) =>
+        switch (
+          EvaluatorStep.get_status(~settings=CoreSettings.on, outgoing, env)
+        ) {
+        | AvailableSteps([]) => true
+        | AvailableSteps([_, ..._])
+        | AutoStep(_) => false
+        }
+      | _ => false
+      }
+    | None => false
+    };
+
+  /* The `n` for which the checker's `from <n+1>th <node> do` finds
+   * `node` itself in `goal` rather than an equal node before it.
+   *
+   * None if `node` holds a negative number. Evaluation produces those,
+   * but source can't spell them: written out, `-5` reads back as a
+   * negation, which the checker doesn't match against the number. */
+  let checker_idx = (goal: Exp.t, node: Exp.t): option(int) => {
+    let rec has_negative_number = (e: Exp.t) =>
+      switch (Exp.term_of(e)) {
+      | Atom(Int(n)) => Bigint.compare(n, Bigint.of_int(0)) < 0
+      | Atom(SInt(n)) => n < 0
+      | Atom(Float(f)) => f < 0.0
+      | _ => List.exists(~f=has_negative_number, Occurrence.children(e))
+      };
+    has_negative_number(node) ? None : Occurrence.index(node, goal);
+  };
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type kind =
+    /* Evaluation's own step at the source, which the checker takes. */
+    | Evaluation(EvaluatorStep.step)
+    /* A redex evaluation takes no step at, such as a named function
+     * applied to something that isn't a value yet, which `step`
+     * contracts (`ProofCheck.Beta`). */
+    | Contraction;
+
+  /* A step on offer, by its source: the node that taking it focuses on
+   * to write `step`. */
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type offer = {
+    source: Id.t,
+    kind,
+  };
+
+  /* The steps to offer on `goal`. A step with no source the checker can
+   * find isn't offered, and steps with the same source are offered once.
+   * A step at the whole goal needs no selector, so it is offered even
+   * where `checker_idx` refuses one. */
+  let offered = (~settings: CoreSettings.t, ~env, goal: Exp.t): list(offer) => {
+    let has_selector = (node: Exp.t) =>
+      Id.equal(Exp.rep_id(node), Exp.rep_id(goal))
+      || checker_idx(goal, node) != None;
+    let evaluation = (s: EvaluatorStep.step) =>
+      self_and_ancestors(EvaluatorStep.get_step_id(s), goal)
+      |> Option.value(~default=[])
+      |> List.find_map(~f=node =>
+           switch (checker_step(~env, node)) {
+           | Some(step) when has_selector(node) =>
+             Some({
+               source: Exp.rep_id(node),
+               kind: Evaluation(step),
+             })
+           | _ => None
+           }
+         );
+    /* Every step, not the one the evaluator would take next: a hidden
+     * step it would take first, such as dropping an ascription, would hide
+     * the steps on every other operand. */
+    let evaluations =
+      EvaluatorStep.all_steps(~settings, goal, env)
+      |> List.filter_map(~f=evaluation)
+      |> ListUtil.dedup_f((a, b) => Id.equal(a.source, b.source));
+    let contractions =
+      Occurrence.in_source_order(~stop=_ => false, goal)
+      |> List.filter(~f=node =>
+           ProofCheck.Beta.redex(~env, node) != None
+           && checker_step(~env, node) == None
+           && has_selector(node)
+         )
+      |> List.map(~f=node =>
+           {
+             source: Exp.rep_id(node),
+             kind: Contraction,
+           }
+         );
+    evaluations @ contractions;
+  };
+};
+
+/* The program a stepper's proof is checked in: the statics the checker
+ * reads, and the variables and types in scope at the theorem. The
+ * checker's scope holds only the theorems and the proof's binders, so a
+ * goal's editor is typed in that scope widened with these. */
+module Program = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    info_map: Statics.Map.t,
+    typing: Ctx.t,
+  };
+
+  let statics = (program: t): ProofStatics.t =>
+    ProofStatics.of_info_map(program.info_map);
+
+  /* What an expression in `scope` is typed in. */
+  let typing_ctx = (program: t, scope: SemanticCtx.t): Ctx.t =>
+    SemanticCtx.with_typing(program.typing, scope) |> SemanticCtx.get_ctx;
+
+  /* `proof` checked from `goal` in `scope`, rather than as part of its
+   * theorem. */
+  let checked =
+      (program: t, ~scope: SemanticCtx.t, ~goal: Exp.t, proof: Proof.t)
+      : ProofMap.t =>
+    Evaluator.Proofs.check_proof(
+      ~statics=statics(program),
+      ~ctx=scope,
+      ~goal,
+      proof,
+    );
+
+  /* `proof` checked as `checked` does, or None if the checker marks any
+   * step of it. */
+  let check =
+      (program: t, ~scope: SemanticCtx.t, ~goal: Exp.t, proof: Proof.t)
+      : option(ProofMap.t) => {
+    let checked = checked(program, ~scope, ~goal, proof);
+    ProofMap.error_ids(checked) == [] ? Some(checked) : None;
+  };
+
+  /* The goal `proof` leaves, checked as `check` does, or None if it
+   * leaves the goal as it was shown. Such a step could be taken forever:
+   * `step` on `int_of_string("abc")` looks up the builtin and wraps the
+   * call in an error hole, and both print as before. */
+  let outgoing =
+      (program: t, ~scope: SemanticCtx.t, ~goal: Exp.t, proof: Proof.t)
+      : option(Exp.t) => {
+    open OptUtil.Syntax;
+    let rec shown = (e: Exp.t) =>
+      Exp.map_term(
+        ~f_exp=
+          (continue, e) =>
+            switch (Exp.term_of(e)) {
+            | DynamicErrorHole(inner, _) => shown(inner)
+            | BuiltinFun(name) => Exp.fresh(Var(name))
+            | _ => continue(e)
+            },
+        e,
+      );
+    let* checked = check(program, ~scope, ~goal, proof);
+    let* entry = ProofMap.lookup(Proof.rep_id(proof), checked);
+    let* outgoing = entry.outgoing;
+    Exp.fast_equal(shown(outgoing), shown(goal)) ? None : Some(outgoing);
+  };
+};
+
+/* A step to write, and where it acts: on the row's whole goal, or through
+ * a focus on one occurrence in it. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type pick = {
+  at: option(target),
+  step: Proof.t,
+}
+and target = {
+  /* The occurrence, a node of the goal. */
+  node: Exp.t,
+  /* What the focus writes, and which of its matches the occurrence is,
+   * counting from 0. */
+  selector: Exp.t,
+  index: int,
+};
+
+/* The proof `pick` writes on its own: its step, focused on its target. */
+let focused = (pick: pick): Proof.t =>
+  switch (pick.at) {
+  | None => pick.step
+  | Some({selector, index, _}) =>
+    Proof.fresh(Terms.focus(~selector, ~index, pick.step))
+  };
+
+/* A row's goal, prepared for stepping: its editor, which holds the
+ * selection, and the steps on offer. Preparing one is expensive, so the
+ * stepper keeps it with the goal it was made from (see `is_for`). The
+ * goal is shown as the checker keeps it, naming the program's
+ * definitions. */
+module Goal = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    written: Exp.t,
+    /* The scope the checker checks the goal's steps in. */
+    ctx: SemanticCtx.t,
+    program: Program.t,
+    editor: CodeSelectable.Model.t,
+    /* `written` as the editor draws it: its text read back as a term,
+     * with the folds the editor draws and without the ascriptions it
+     * hides. */
+    drawn: Exp.t,
+    eval_steps: list(EvalSteps.offer),
+    /* Equalities in `written` that reflexivity closes. */
+    refls: list(Exp.t),
+    /* What the goal was built with: how it prints, and which steps it
+     * offers. */
+    settings: CoreSettings.t,
+  };
+
+  let env = (goal: t) => SemanticCtx.get_env(goal.ctx);
+
+  let statics = (goal: t): ProofStatics.t => Program.statics(goal.program);
+
+  /* What the goal is typed in. The goal is a checked term, so its numbers
+   * and operators already have the format `use` gave them. */
+  let typing_ctx = (goal: t): Ctx.t =>
+    Program.typing_ctx(goal.program, goal.ctx);
+
+  /* What the box's text is typed in: the goal's scope, reading numbers
+   * and operators in the format `use` chose where the theorem is, as the
+   * text will be read once it is written into the program. */
+  let writing_ctx = (goal: t): Ctx.t =>
+    Ctx.set_use_mode(typing_ctx(goal), goal.program.typing.use_mode);
+
+  /* Where a step picked on `node` acts: through a focus, unless `node` is
+   * the whole goal. The focus writes `node` with as much of it replaced by
+   * `$e` as still selects `node`, so the step survives edits to the parts
+   * of the goal it doesn't need. */
+  let target = (goal: t, node: Exp.t): option(target) =>
+    Id.equal(Exp.rep_id(node), Exp.rep_id(goal.written))
+      ? None
+      : {
+        let (selector, index) =
+          Occurrence.generalize(
+            ~statics=statics(goal),
+            ~env=env(goal),
+            ~index=
+              Occurrence.index(node, goal.written)
+              |> Option.value(~default=0),
+            node,
+            Exp.rep_id(node),
+            goal.written,
+          );
+        Some({
+          node,
+          selector,
+          index,
+        });
+      };
+
+  /* `step` picked on `node`, or None if no selector the checker reads
+   * back from the proof's text finds `node` (`EvalSteps.checker_idx`). A
+   * step at the root needs no selector. */
+  let pick_at = (goal: t, node: Exp.t, step: Proof.t): option(pick) =>
+    (
+      Id.equal(Exp.rep_id(node), Exp.rep_id(goal.written))
+        ? Some(0) : EvalSteps.checker_idx(goal.written, node)
+    )
+    |> Option.map(~f=_ =>
+         {
+           at: target(goal, node),
+           step,
+         }
+       );
+
+  /* What taking the step with source `source` writes: `step`, focused on
+   * the source. */
+  let step_at = (goal: t, source: Id.t): option(pick) =>
+    Option.bind(Exp.find_by_id(source, goal.written), ~f=node =>
+      pick_at(goal, node, Proof.fresh(EvalStep))
+    );
+
+  /* Reflexivity is the `refl` axiom at the equality `node`. */
+  let refl_at = (goal: t, node: Exp.t): option(pick) =>
+    pick_at(
+      goal,
+      node,
+      Proof.fresh(
+        Terms.axiom_step(~direction=Direction.Right, ~equality="refl"),
+      ),
+    );
+
+  /* Whether the step `pick` writes is one to offer. Every step and
+   * reflexivity is checked here, as its goal is prepared, and one the
+   * checker marks, or that changes nothing, is never offered. */
+  let offers = (goal: t, pick: pick): bool =>
+    Program.outgoing(
+      goal.program,
+      ~scope=goal.ctx,
+      ~goal=goal.written,
+      focused(pick),
+    )
+    != None;
+
+  let mk =
+      (
+        ~settings: CoreSettings.t,
+        ~program: Program.t,
+        ~ctx: SemanticCtx.t,
+        written: Exp.t,
+      )
+      : t => {
+    let env = SemanticCtx.get_env(ctx);
+    /* The editor draws `written` printed, and its statics are those of
+     * `written` itself, as a result's are of its value. The text read
+     * back is another term: its `+` is an Int's again, whatever number
+     * format `use` gave the program's. That term is kept as `drawn`. */
+    let drawn = ref(written);
+    let editor =
+      CodeSelectable.Model.mk_from_exp(~settings, ~root=Exp, written)
+      |> CodeEditable.Update.calculate(
+           ~settings,
+           ~is_edited=true,
+           ~is_dynamic_term=true,
+           ~dynamics=Dynamics.Map.empty,
+           ~stitch=
+             read => {
+               drawn := read;
+               written;
+             },
+           ~ctx=Program.typing_ctx(program, ctx),
+         );
+    let bare = {
+      written,
+      ctx,
+      program,
+      editor,
+      drawn: drawn^,
+      eval_steps: [],
+      refls: [],
+      settings,
+    };
+    let eval_steps =
+      EvalSteps.offered(~settings, ~env, written)
+      |> List.filter(~f=(o: EvalSteps.offer) =>
+           Option.exists(step_at(bare, o.source), ~f=offers(bare))
+         );
+    let step_ids = List.map(~f=(o: EvalSteps.offer) => o.source, eval_steps);
+    let refls =
+      MatchExp.find_refls(
+        ~statics=Program.statics(program),
+        ~defs=env,
+        written,
+      )
+      |> List.filter(~f=e =>
+           !List.mem(step_ids, Exp.rep_id(e), ~equal=Id.equal)
+           && Option.exists(refl_at(bare, e), ~f=offers(bare))
+         );
+    {
+      ...bare,
+      eval_steps,
+      refls,
+    };
+  };
+
+  /* Whether `goal`'s offers hold for `written` in `ctx` and `program`:
+   * the same goal, with the same facts and binders in scope; the
+   * same text defining each name it or a fact uses, as a step can unfold
+   * any of them, and the names those use; and the same types for its
+   * parts. The checker reads those by id, and a goal kept from an earlier
+   * check may have ids of its own. */
+  let is_for =
+      (goal: t, ~program: Program.t, ~ctx: SemanticCtx.t, written: Exp.t)
+      : bool => {
+    let rec text = (e: Exp.t): Exp.t =>
+      switch (Exp.term_of(e)) {
+      | Closure(_, inner) => text(inner)
+      | FixF(p, body, Some(_)) => Exp.fresh(FixF(p, body, None))
+      | _ => e
+      };
+    let names = (e: Exp.t): list(Var.t) => {
+      let found = ref([]);
+      let _: Exp.t =
+        Exp.map_term(
+          ~f_exp=
+            (continue, e) =>
+              switch (Exp.term_of(e)) {
+              | Var(x) =>
+                found := [x, ...found^];
+                e;
+              | _ => continue(e)
+              },
+          e,
+        );
+      found^;
+    };
+    let same_entry = (a: Ctx.entry, b: Ctx.entry) =>
+      switch (a, b) {
+      | (TheoremEntry(a), TheoremEntry(b)) =>
+        String.equal(a.name, b.name)
+        && Option.equal(Exp.fast_equal, a.prop, b.prop)
+        && List.equal(
+             String.equal,
+             SemanticCtx.rebound(goal.ctx, a.id),
+             SemanticCtx.rebound(ctx, b.id),
+           )
+      | (VarEntry(a), VarEntry(b)) =>
+        String.equal(a.name, b.name) && Typ.fast_equal(a.typ, b.typ)
+      | _ => phys_equal(a, b)
+      };
+    let (statics_before, statics_after) = (
+      statics(goal),
+      Program.statics(program),
+    );
+    let rec same_types = (a: Exp.t, b: Exp.t) => {
+      let same = Option.equal(Typ.fast_equal);
+      let (a_kids, b_kids) = (
+        Occurrence.children(a),
+        Occurrence.children(b),
+      );
+      same(
+        statics_before.typ(Exp.rep_id(a)),
+        statics_after.typ(Exp.rep_id(a)),
+      )
+      && same(
+           statics_after.typ(Exp.rep_id(a)),
+           statics_after.typ(Exp.rep_id(b)),
+         )
+      && List.length(a_kids) == List.length(b_kids)
+      && List.for_all2_exn(a_kids, b_kids, ~f=same_types);
+    };
+    let before = env(goal);
+    let after = SemanticCtx.get_env(ctx);
+    let rec same_definitions = (seen, todo) =>
+      switch (todo) {
+      | [] => true
+      | [x, ...todo] when List.mem(seen, x, ~equal=String.equal) =>
+        same_definitions(seen, todo)
+      | [x, ...todo] =>
+        switch (Environment.lookup(before, x), Environment.lookup(after, x)) {
+        | (None, None) => same_definitions([x, ...seen], todo)
+        | (Some(a), Some(b)) =>
+          (phys_equal(a, b) || Exp.fast_equal(text(a), text(b)))
+          && same_definitions([x, ...seen], names(text(b)) @ todo)
+        | (Some(_), None)
+        | (None, Some(_)) => false
+        }
+      };
+    let fact_names =
+      List.concat_map(
+        ~f=((_, _, fact)) => names(fact),
+        SemanticCtx.facts(ctx),
+      );
+    Exp.fast_equal(goal.written, written)
+    && (
+      phys_equal(goal.ctx, ctx)
+      || List.equal(same_entry, goal.ctx.ctx.entries, ctx.ctx.entries)
+      && (
+        phys_equal(before, after)
+        || same_definitions([], names(written) @ fact_names)
+      )
+    )
+    && (
+      phys_equal(goal.program, program)
+      && phys_equal(goal.written, written)
+      || same_types(goal.written, written)
+    );
+  };
+
+  /* The ids of the offered steps' sources, where their underlines go. */
+  let step_ids = (goal: t): list(Id.t) =>
+    List.map(~f=(o: EvalSteps.offer) => o.source, goal.eval_steps);
+
+  /* Where the underline marking what `row`'s step acts on goes. A goal
+   * carried over from an earlier check prints the same as `row.goal` but
+   * may not share its ids, so the part is found by its position in
+   * `row.goal`.
+   *
+   * The editor may not draw that node. Inside a folded lambda it is in
+   * the editor's term but not drawn, so the underline goes on the nearest
+   * drawn node around it there, the fold. A hidden ascription isn't in the
+   * editor's term at all, so the underline goes on the first drawn node
+   * inside it. */
+  let acts_on = (goal: t, row: StepperRows.t): option(Id.t) => {
+    let syntax = goal.editor.editor.syntax;
+    let drawn = (e: Exp.t) =>
+      TermData.extreme_measures(
+        Exp.rep_id(e),
+        syntax.term_data,
+        CachedSyntax.measured(syntax),
+      )
+      != None;
+    let rec inside = (e: Exp.t) =>
+      drawn(e)
+        ? Some(e)
+        : (
+          switch (Occurrence.children(e)) {
+          | [child] => inside(child)
+          | _ => None
+          }
+        );
+    let editor_term = goal.drawn;
+    switch (row.goal, row.acts_on) {
+    | (Some(row_goal), Some(part)) =>
+      Occurrence.at_same_position(~from=row_goal, ~onto=goal.written, part)
+      |> Option.bind(_, ~f=(node: Exp.t) =>
+           switch (self_and_ancestors(Exp.rep_id(node), editor_term)) {
+           | Some(path) => List.find(~f=drawn, path)
+           | None => inside(node)
+           }
+         )
+      |> Option.map(~f=Exp.rep_id)
+    | (None, _)
+    | (_, None) => None
+    };
+  };
+
+  /* The node the user selected in the goal's editor, read off the editor
+   * itself so it can't lag the selection. */
+  let selected = (goal: t): option(Exp.t) => {
+    let editor = goal.editor.editor;
+    let node = seg =>
+      TermData.get_root_id_using_ranges(
+        seg,
+        editor.syntax.term_data,
+        CachedSyntax.measured(editor.syntax),
+      )
+      |> Option.bind(_, ~f=id => Exp.find_by_id(id, goal.written));
+    /* Spaces at the edges of a selection (a drag that starts in the space
+     * before a term) belong to no term, and would widen it to the term
+     * around them. */
+    let trim = (seg: Segment.t) => {
+      let space = (p: Piece.t) =>
+        switch (p) {
+        | Secondary(_) => true
+        | _ => false
+        };
+      seg
+      |> List.drop_while(~f=space)
+      |> List.rev
+      |> List.drop_while(~f=space)
+      |> List.rev;
+    };
+    /* Parentheses the printer adds for precedence are in the editor but
+     * not in the goal: selecting them selects what they enclose. A
+     * selection made with the mouse holds them as their two shards around
+     * what they enclose, rather than as one tile, so a shard of
+     * parentheses at either end is dropped too. */
+    let shard_of_parens = (shard, p: Piece.t) =>
+      switch (p) {
+      | Tile({form: Compound(Parens), shards, _}) =>
+        List.equal(Int.equal, shards, [shard])
+      | _ => false
+      };
+    let unshard = (seg: Segment.t) => {
+      let seg =
+        switch (seg) {
+        | [first, ...rest] when shard_of_parens(0, first) => rest
+        | _ => seg
+        };
+      switch (List.rev(seg)) {
+      | [last, ...rest] when shard_of_parens(1, last) => List.rev(rest)
+      | _ => seg
+      };
+    };
+    let rec of_segment = (seg: Segment.t) => {
+      let seg = trim(seg);
+      switch (node(seg)) {
+      | Some(part) => Some(part)
+      | None =>
+        switch (seg) {
+        | [Tile({form: Compound(Parens), children: [inner], _})] =>
+          of_segment(inner)
+        | _ =>
+          let inner = unshard(seg);
+          List.length(inner) < List.length(seg) ? of_segment(inner) : None;
+        }
+      };
+    };
+    of_segment(editor.state.zipper.selection.content);
+  };
+
+  /* `goal` built again with `settings`. The node that was selected is
+   * selected again, or the caret goes back to the node it was at. */
+  let rebuild = (~settings: CoreSettings.t, goal: t): t => {
+    let rebuilt =
+      mk(~settings, ~program=goal.program, ~ctx=goal.ctx, goal.written);
+    let zipper = goal.editor.editor.state.zipper;
+    let (node, restore) =
+      switch (selected(goal)) {
+      | Some(node) => (
+          Some(Exp.rep_id(node)),
+          (id => Action.Select(Term(Id(id, zipper.selection.focus)))),
+        )
+      | None => (
+          Indicated.index(zipper),
+          (id => Action.Move(Goal(TileId(id)))),
+        )
+      };
+    let moved =
+      Option.bind(node, ~f=id =>
+        Editor.Update.update(
+          ~settings,
+          restore(id),
+          rebuilt.editor.statics,
+          rebuilt.editor.dynamics,
+          rebuilt.editor.editor,
+        )
+        |> Stdlib.Result.to_option
+      );
+    switch (moved) {
+    | Some(editor) => {
+        ...rebuilt,
+        editor: {
+          ...rebuilt.editor,
+          editor,
+        },
+      }
+    | None => rebuilt
+    };
+  };
+};
+
+// Picking
+
+/* The patch writing `pick` as a row of its own after `row`'s goal. */
+let write = (row: StepperRows.t, pick: pick): Patches.patch =>
+  Patches.write(row, focused(pick));
+
+/* The patch writing `steps` after `row`'s goal, one row each, or None
+ * for no steps. */
+let write_steps =
+    (row: StepperRows.t, steps: list(Proof.t)): option(Patches.patch) =>
+  switch (List.rev(steps)) {
+  | [] => None
+  | [last, ...earlier] =>
+    Some(
+      Patches.write(
+        row,
+        List.fold_left(
+          ~f=(rest, step) => Proof.fresh(Seq(step, rest)),
+          ~init=last,
+          earlier,
+        ),
+      ),
+    )
+  };
+
+/* What taking the `idx`-th offered step writes. */
+let take_step = (goal: Goal.t, idx: int): option(pick) =>
+  Option.bind(List.nth(goal.eval_steps, idx), ~f=(o: EvalSteps.offer) =>
+    Goal.step_at(goal, o.source)
+  );
+
+/* `proof` checked from `written` in `goal`'s scope, as `Program.check`
+ * does. */
+let check =
+    (goal: Goal.t, written: Exp.t, proof: Proof.t): option(ProofMap.t) =>
+  Program.check(goal.program, ~scope=goal.ctx, ~goal=written, proof);
+
+/* The goal a step of a checked proof leaves. */
+let outgoing_of = (checked: ProofMap.t, step: Proof.t): option(Exp.t) =>
+  Option.bind(ProofMap.lookup(Proof.rep_id(step), checked), ~f=e =>
+    e.outgoing
+  );
+
+/* The goal `proof` leaves from `written`, as `Program.outgoing` gives
+ * it. */
+let outgoing = (goal: Goal.t, written: Exp.t, proof: Proof.t): option(Exp.t) =>
+  Program.outgoing(goal.program, ~scope=goal.ctx, ~goal=written, proof);
+
+/* A scope's citable rules: its own facts and theorems, then the builtin
+ * axioms, which `ProofCtx.of_theorem_ctx` lists last. */
+let scope_and_axioms =
+    (ctx: SemanticCtx.t): (list(ProofCtx.entry), list(ProofCtx.entry)) => {
+  let all =
+    ProofCtx.of_theorem_ctx(
+      ~builtins=Axioms.v,
+      ~captured=ctx.captured,
+      SemanticCtx.get_ctx(ctx),
+    );
+  ListUtil.split_n(List.length(all) - List.length(Axioms.v), all);
+};
+
+// The write box
+
+/* What Tab takes in an empty write box: reflexivity when it closes the
+ * goal, or else the goal's next eval step. With part of the goal selected,
+ * the step is the selection's own, and the ghost is what the selection
+ * becomes. */
+module Ghost = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    /* The rule's name, shown beside the Tab key. */
+    rule: string,
+    pick,
+    /* As the row would show it. */
+    result: Exp.t,
+  };
+
+  let mk = (goal: Goal.t, ~selected: option(Exp.t)): option(t) => {
+    open OptUtil.Syntax;
+    /* A step on `(1 + 1)` has the parens as its source, so a selection of
+     * `1 + 1` takes in the parens around it. */
+    let rec widen = (node, ancestors) =>
+      switch (ancestors) {
+      | [parens, ...rest] =>
+        switch (Exp.term_of(parens)) {
+        | Parens(_) => widen(parens, rest)
+        | _ => node
+        }
+      | [] => node
+      };
+    let node =
+      switch (selected) {
+      | Some(s) =>
+        switch (self_and_ancestors(Exp.rep_id(s), goal.written)) {
+        | Some([_, ...ancestors]) => widen(s, ancestors)
+        | Some([])
+        | None => s
+        }
+      | None => goal.written
+      };
+    let is_node = (e: Exp.t) => Id.equal(Exp.rep_id(e), Exp.rep_id(node));
+    let inside = id => Exp.find_by_id(id, node) != None;
+    /* The step to take in `node`. On an equation, a part that also occurs
+     * on the other side is left alone, as stepping it only makes the sides
+     * differ, and the left side goes first; then the outermost part. With
+     * nothing selected, only evaluation's own steps count, so a redex it
+     * won't contract yet doesn't displace the step it takes.
+     *
+     * A step that leaves a `case` with no arm picked is passed over, as
+     * it only writes out the function's cases, unless its part is the
+     * very thing selected. */
+    let preferred_step = {
+      let asked_for = (source: Exp.t) => selected != None && is_node(source);
+      let passed_over = (source: Exp.t) =>
+        !asked_for(source)
+        && EvalSteps.leaves_unpicked_case(~env=Goal.env(goal), source);
+      let sides =
+        switch (Exp.term_of(ProofSyntax.unwrap(node))) {
+        | BinOp(Poly(Equals), l, r) => Some((l, r))
+        | _ => None
+        };
+      let rank = (source: Exp.t) => {
+        let (shared, right) =
+          switch (sides) {
+          | Some((l, r)) =>
+            let on_left = Exp.find_by_id(Exp.rep_id(source), l) != None;
+            (Occurrence.index(source, on_left ? r : l) != None, !on_left);
+          | None => (false, false)
+          };
+        let depth =
+          self_and_ancestors(Exp.rep_id(source), node)
+          |> Option.value_map(~default=0, ~f=List.length);
+        (shared, right, depth);
+      };
+      goal.eval_steps
+      |> List.mapi(~f=(idx, offer) => (idx, offer))
+      |> List.filter(~f=((_, offer: EvalSteps.offer)) =>
+           inside(offer.source)
+           && (
+             switch (selected, offer.kind) {
+             | (None, Contraction) => false
+             | (Some(_), _)
+             | (None, Evaluation(_)) => true
+             }
+           )
+         )
+      |> List.filter_map(~f=((idx, offer: EvalSteps.offer)) =>
+           Exp.find_by_id(offer.source, goal.written)
+           |> Option.map(~f=source => (rank(source), idx, source))
+         )
+      |> List.stable_sort(~compare=((a, _, _), (b, _, _)) =>
+           compare(a, b)
+         )
+      |> List.find(~f=((_, _, source)) => !passed_over(source))
+      |> Option.map(~f=((_, idx, _)) => idx);
+    };
+    /* Reflexivity inside the part, as in `n == 1 ==> n == n`, only when
+     * no eval step is left. */
+    let candidate =
+      switch (List.exists(~f=is_node, goal.refls), preferred_step) {
+      | (true, _) =>
+        Goal.refl_at(goal, node) |> Option.map(~f=pick => ("refl", pick))
+      | (false, Some(idx)) =>
+        take_step(goal, idx) |> Option.map(~f=pick => ("step", pick))
+      | (false, None) =>
+        List.find(~f=(e: Exp.t) => inside(Exp.rep_id(e)), goal.refls)
+        |> Option.bind(~f=Goal.refl_at(goal))
+        |> Option.map(~f=pick => ("refl", pick))
+      };
+    let* (rule, pick) = candidate;
+    let proof = focused(pick);
+    let* checked = check(goal, goal.written, proof);
+    /* What `node` becomes. A focus keeps the ids around the occurrence it
+     * replaces, so a selection wider than the step's own part is found by
+     * its id. */
+    let+ result =
+      switch (pick.at) {
+      | Some({node: part, _})
+          when !Id.equal(Exp.rep_id(part), Exp.rep_id(node)) =>
+        outgoing_of(checked, proof)
+        |> Option.bind(_, ~f=Exp.find_by_id(Exp.rep_id(node)))
+      | Some(_)
+      | None => outgoing_of(checked, pick.step)
+      };
+    {
+      rule,
+      pick,
+      result,
+    };
+  };
+};
```

</details>

<details open>
<summary><code>src/web/app/editors/stepper/StepSearch.re</code> · StepSearch.re: the breadth-first quick search.</summary>

<!-- changetour:hunk file="src/web/app/editors/stepper/StepSearch.re" highlights="new:1-32" summary="StepSearch.re: the breadth-first quick search." baseBlob="663a0d4f3208875752f549945db44bec005847a4" -->

```diff
@@ -0,0 +1,815 @@
+open Util;
+open Language;
+open Poly;
+
+/* The write box's quick search: the steps that take a row's goal to the
+ * goal the user typed, found by breadth-first search, so the fewest steps
+ * win.
+ *
+ * Its moves are steps a user could write: `step`, at the goal's root or
+ * through a focus on a part that can step; reflexivity; and each fact,
+ * theorem and axiom in either direction, at each part it rewrites.
+ * Where `step` reaches the typed goal in as few steps as a rule, it is
+ * found first, as it is tried first.
+ * Each candidate is checked by the checker against the goal it starts
+ * from, not by checking the theorem again, so a step found is a step the
+ * checker accepts.
+ *
+ * Moves act only inside the smallest part of the goal that differs from
+ * the typed goal: a step elsewhere would change something already right.
+ * With part of the goal selected, the first step acts inside that part
+ * instead, so a step that also works on a smaller part still acts on the
+ * part the user chose.
+ * A rule can rewrite most goals somehow (`rewriteleft not_not` turns any
+ * boolean `b` into `!!b`), so a rule's step is kept only if it shrinks
+ * that part; a `step`, which may unfold a definition first, is kept
+ * either way.
+ *
+ * The search goes `max_depth` steps deep, one more on a small goal, and
+ * checks at most `max_checks` candidates. It runs in
+ * slices (`run`), so a slow check never holds up typing for longer than
+ * one candidate takes. */
+
+module Picker = StepperPicker;
+
+let max_depth = 3;
+/* A goal of at most this many nodes is searched one step deeper. */
+let small_goal = 15;
+let max_checks = 300;
+/* The parts a step may act on, nearest the differing part first. */
+let max_parts = 40;
+
+/* A goal the search reached, the steps that reach it, in order, and the
+ * size of its part that differs from the typed goal. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type node = {
+  goal: Exp.t,
+  steps: list(Proof.t),
+  differs: int,
+};
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type move =
+  | Eval
+  | Rule;
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type status =
+  | Searching
+  /* No steps when the typed goal is the goal already. */
+  | Found(list(Proof.t))
+  | NotFound;
+
+[@deriving (show({with_path: false}), sexp, yojson)]
+type t = {
+  /* The typed goal, without ascriptions, as every goal is compared. */
+  wanted: Exp.t,
+  /* The selected part of the goal, by id, and its typed replacement, as
+   * compared: where the first step acts. */
+  selected: option((Id.t, Exp.t)),
+  status,
+  /* The node being expanded, with its candidate steps not yet checked. */
+  expanding: option((node, list((move, Proof.t)))),
+  /* The nodes to expand at this depth, and those reached for the next. */
+  frontier: list(node),
+  next: list(node),
+  /* Every goal reached, in the form `wanted` is in. */
+  seen: list(Exp.t),
+  checks: int,
+  depth: int,
+};
+
+/* Goals compared up to ascriptions and the names of binders. */
+let same = Equality.ignoring_ascriptions.exp;
+
+/* A goal as it is compared: without ascriptions, and with a negated
+ * number read as the negative number. Evaluation gives `-3` as a number,
+ * while typing `-3` gives the negation of `3`. */
+let comparable = (e: Exp.t): Exp.t =>
+  DHExp.strip_ascriptions(e)
+  |> Exp.map_term(~f_exp=(continue, e) => {
+       let (term, rewrap) = Exp.unwrap(e);
+       switch (term) {
+       | UnOp(Int(Minus), {term: Atom(Int(n)), _}) =>
+         rewrap(Atom(Int(Bigint.neg(n))))
+       | _ => continue(e)
+       };
+     });
+
+/* Whether `e` is the typed goal: as written, or else once the scope's
+ * definitions they name are unfolded where they differ. */
+let reaches = (goal: Picker.Goal.t, e: Exp.t, wanted: Exp.t): bool =>
+  same(e, wanted)
+  || MatchExp.equal_modulo(~defs=Picker.Goal.env(goal), e, wanted);
+
+let rec unwrap = (e: Exp.t): Exp.t =>
+  switch (Exp.term_of(e)) {
+  | Parens(inner)
+  | Asc(inner, _) => unwrap(inner)
+  | _ => e
+  };
+
+/* The smallest part of `goal` holding every difference from `wanted`,
+ * with the matching part of `wanted`, or None if they are the same. A
+ * part in parens comes with its parens, where the checker's step on it
+ * starts. */
+let rec differing = (goal: Exp.t, wanted: Exp.t): option((Exp.t, Exp.t)) => {
+  let (g, w) = (unwrap(goal), unwrap(wanted));
+  let (gs, ws) = (Occurrence.children(g), Occurrence.children(w));
+  let pairs =
+    Exp.cls_of_term(Exp.term_of(g)) == Exp.cls_of_term(Exp.term_of(w))
+    && List.length(gs) == List.length(ws)
+      ? Some(List.zip_exn(gs, ws)) : None;
+  switch (
+    same(g, w),
+    Option.map(~f=List.filter(~f=((a, b)) => !same(a, b)), pairs),
+  ) {
+  | (true, _) => None
+  | (false, Some([(a, b)])) =>
+    switch (differing(a, b)) {
+    | Some(_) as part => part
+    | None => Some((goal, wanted))
+    }
+  | (false, _) => Some((goal, wanted))
+  };
+};
+
+let rec size = (e: Exp.t): int =>
+  List.fold_left(
+    ~f=(n, child) => n + size(child),
+    ~init=1,
+    Occurrence.children(e),
+  );
+
+let differs = (compared: Exp.t, wanted: Exp.t): int =>
+  differing(compared, wanted)
+  |> Option.value_map(~default=0, ~f=((p, _)) => size(p));
+
+let start =
+    (goal: Picker.Goal.t, ~selected: option((Id.t, Exp.t)), ~wanted: Exp.t)
+    : t => {
+  let wanted = comparable(wanted);
+  let here = comparable(goal.written);
+  {
+    wanted,
+    selected:
+      Option.map(~f=((id, typed)) => (id, comparable(typed)), selected),
+    status: reaches(goal, here, wanted) ? Found([]) : Searching,
+    expanding: None,
+    frontier: [
+      {
+        goal: goal.written,
+        steps: [],
+        differs: differs(here, wanted),
+      },
+    ],
+    next: [],
+    seen: [here],
+    checks: 0,
+    depth: size(here) <= small_goal ? max_depth + 1 : max_depth,
+  };
+};
+
+/* A goal prepared for proposing steps on: as written, and without
+ * ascriptions, as it is compared. */
+module Prepared = {
+  type t = {
+    written: Exp.t,
+    compared: Exp.t,
+  };
+
+  let mk = (written: Exp.t): t => {
+    written,
+    compared: comparable(written),
+  };
+
+  /* The parts of `root` a step may act on, nearest it first, each as it
+   * is compared. */
+  let parts = (p: t, root: Exp.t): list((Exp.t, Exp.t)) => {
+    let rec breadth_first = (found, n, queue) =>
+      switch (queue) {
+      | [] => List.rev(found)
+      | _ when n >= max_parts => List.rev(found)
+      | [e, ...rest] =>
+        breadth_first([e, ...found], n + 1, rest @ Occurrence.children(e))
+      };
+    breadth_first([], 0, [root])
+    |> List.filter_map(~f=node =>
+         Exp.find_by_id(Exp.rep_id(node), p.compared)
+         |> Option.map(~f=compared => (node, compared))
+       );
+  };
+
+  /* `step` at `node`: through a focus, unless `node` is the whole goal. */
+  let at = (p: t, node: Exp.t, step: TermBase.Proof.term): option(Proof.t) =>
+    Id.equal(Exp.rep_id(node), Exp.rep_id(p.written))
+      ? Some(Proof.fresh(step))
+      : Picker.EvalSteps.checker_idx(p.written, node)
+        |> Option.map(~f=index =>
+             Proof.fresh(
+               Picker.Terms.focus(~selector=node, ~index, Proof.fresh(step)),
+             )
+           );
+};
+
+/* The uses of the scope's facts, theorems and axioms at `parts`, or of
+ * the one named `only`: each as the part, and the step rewriting it,
+ * kept if `keep` takes the part and what the rule rewrites it to. */
+let rule_uses =
+    (
+      ~only: option(string)=None,
+      ~keep: (Exp.t, Exp.t) => bool,
+      goal: Picker.Goal.t,
+      p: Prepared.t,
+      parts: list((Exp.t, Exp.t)),
+    )
+    : list((Exp.t, Proof.t)) => {
+  let statics = Picker.Goal.statics(goal);
+  let (scope, axioms) = Picker.scope_and_axioms(goal.ctx);
+  scope
+  @ axioms
+  |> List.filter(~f=(entry: ProofCtx.entry) =>
+       !entry.is_captured
+       && !entry.is_shadowed
+       && !String.equal(entry.name, "refl")
+       && Option.value_map(only, ~default=true, ~f=String.equal(entry.name))
+     )
+  |> List.concat_map(~f=(entry: ProofCtx.entry) => {
+       let rule =
+         ProofRule.BoolReading.apply(~statics=Some(statics), entry.rule);
+       /* A side that is just one of the rule's variables matches every
+        * part, as `rewriteleft and_true` rewrites any `a` to `a && true`.
+        * Such a step only wraps the goal, so it isn't proposed. */
+       let rec is_variable = (side: Exp.t) =>
+         switch (Exp.term_of(side)) {
+         | Parens(inner)
+         | Asc(inner, _) => is_variable(inner)
+         | Var(x) =>
+           List.exists(
+             ~f=
+               (binding: Ctx.entry) =>
+                 switch (binding) {
+                 | VarEntry({name, _}) => String.equal(name, x)
+                 | ConstructorEntry(_)
+                 | TVarEntry(_)
+                 | LivelitEntry(_)
+                 | TheoremEntry(_) => false
+                 },
+             rule.bindings,
+           )
+         | _ => false
+         };
+       let (forward, backward) =
+         switch (rule.conclusion) {
+         | Equality(lhs, rhs) => (
+             is_variable(lhs) ? None : Some(lhs),
+             is_variable(rhs) ? None : Some(rhs),
+           )
+         | BoolFact(p) => (Some(p), None)
+         | Other(_) => (None, None)
+         };
+       /* A part whose head can't match is passed over before matching. */
+       let applies = (side, part: Exp.t) =>
+         switch (side) {
+         | Some(side) =>
+           Exp.cls_of_term(Exp.term_of(unwrap(side)))
+           == Exp.cls_of_term(Exp.term_of(unwrap(part)))
+         | None => false
+         };
+       /* Forward first, as a rule is read. */
+       let uses = (side, direction) =>
+         List.filter_map(
+           ~f=
+             ((node, compared)) =>
+               applies(side, compared)
+                 ? {
+                   let (l, r) =
+                     ProofRule.Rewrite.apply(
+                       ~statics,
+                       ~env=Picker.Goal.env(goal),
+                       rule,
+                       compared,
+                     );
+                   switch (direction == Direction.Right ? r : l) {
+                   | Some(result) when keep(node, result) =>
+                     Prepared.at(
+                       p,
+                       node,
+                       Picker.Terms.axiom_step(
+                         ~direction,
+                         ~equality=entry.name,
+                       ),
+                     )
+                     |> Option.map(~f=step => (node, step))
+                   | Some(_)
+                   | None => None
+                   };
+                 }
+                 : None,
+           parts,
+         );
+       uses(forward, Right) @ uses(backward, Left);
+     });
+};
+
+/* The steps to try from `from`, acting inside `part`, a part of it whose
+ * typed replacement is `wanted_part`. */
+let candidates =
+    (
+      goal: Picker.Goal.t,
+      ~wanted: Exp.t,
+      from: node,
+      (part: Exp.t, _wanted_part: Exp.t),
+    )
+    : list((move, Proof.t)) => {
+  let env = Picker.Goal.env(goal);
+  let statics = Picker.Goal.statics(goal);
+  let p = Prepared.mk(from.goal);
+  let within = Prepared.parts(p, part);
+  let part_compared =
+    switch (within) {
+    | [(_, compared), ..._] => compared
+    | [] => comparable(part)
+    };
+  /* Whether rewriting `node` to `result` shrinks the part that differs
+   * from the typed goal. Only the path down to `node` is rebuilt. */
+  let shrinks = (node: Exp.t, result: Exp.t) => {
+    let path =
+      Picker.self_and_ancestors(Exp.rep_id(node), from.goal)
+      |> Option.value(~default=[])
+      |> List.map(~f=Exp.rep_id);
+    let rewritten =
+      Exp.map_term(
+        ~f_exp=
+          (cont, e) =>
+            switch (Exp.rep_id(e)) {
+            | id when Id.equal(id, Exp.rep_id(node)) => result
+            | id when List.mem(path, id, ~equal=Id.equal) => cont(e)
+            | _ => e
+            },
+        p.compared,
+      );
+    differs(rewritten, wanted) < from.differs;
+  };
+  let at = Prepared.at(p);
+  let evals =
+    Picker.EvalSteps.offered(~settings=goal.settings, ~env, from.goal)
+    |> List.filter_map(~f=({source, _}: Picker.EvalSteps.offer) =>
+         Exp.find_by_id(source, part)
+         |> Option.bind(_, ~f=node => at(node, EvalStep))
+       );
+  let refls =
+    MatchExp.find_refls(~statics, ~defs=env, part_compared)
+    |> List.filter_map(~f=e => Exp.find_by_id(Exp.rep_id(e), part))
+    |> List.filter_map(~f=node =>
+         at(
+           node,
+           Picker.Terms.axiom_step(~direction=Right, ~equality="refl"),
+         )
+       );
+  let rules = rule_uses(~keep=shrinks, goal, p, within) |> List.map(~f=snd);
+  List.map(~f=step => (Eval, step), evals)
+  @ List.map(~f=step => (Rule, step), refls @ rules);
+};
+
+/* Searches on until `continue_` says to stop, the search ends, or it
+ * reaches its bounds. */
+let run = (~continue_: unit => bool, goal: Picker.Goal.t, search: t): t => {
+  let rec loop = (t: t) =>
+    switch (t.status, t.expanding, t.frontier) {
+    | (Found(_) | NotFound, _, _) => t
+    | (Searching, _, _) when !continue_() => t
+    | (Searching, _, _) when t.checks >= max_checks => {
+        ...t,
+        status: NotFound,
+      }
+    | (Searching, Some((node, [(move, step), ...rest])), _) =>
+      let t = {
+        ...t,
+        expanding: Some((node, rest)),
+        checks: t.checks + 1,
+      };
+      let reached =
+        Picker.outgoing(goal, node.goal, step)
+        |> Option.map(~f=e => (e, comparable(e)));
+      let steps = node.steps @ [step];
+      switch (reached) {
+      | Some((e, compared)) when !List.exists(~f=same(compared), t.seen) =>
+        let differs =
+          reaches(goal, compared, t.wanted)
+            ? 0 : differs(compared, t.wanted);
+        switch (differs, move) {
+        | (0, _) =>
+          loop({
+            ...t,
+            status: Found(steps),
+          })
+        | (_, Rule) when differs >= node.differs => loop(t)
+        | (_, Eval | Rule) =>
+          loop({
+            ...t,
+            seen: [compared, ...t.seen],
+            next: [
+              {
+                goal: e,
+                steps,
+                differs,
+              },
+              ...t.next,
+            ],
+          })
+        };
+      | Some(_)
+      | None => loop(t)
+      };
+    | (Searching, Some((_, [])) | None, [node, ...rest]) =>
+      /* The differing part is found in the goal as compared, which keeps
+       * the ids of all but the ascriptions it drops. */
+      let compared = comparable(node.goal);
+      let written = (part: Exp.t) =>
+        Picker.self_and_ancestors(Exp.rep_id(part), compared)
+        |> Option.value(~default=[])
+        |> List.find_map(~f=e => Exp.find_by_id(Exp.rep_id(e), node.goal))
+        |> Option.value(~default=node.goal);
+      let selected =
+        switch (node.steps, t.selected) {
+        | ([], Some((id, typed))) =>
+          Exp.find_by_id(id, node.goal)
+          |> Option.map(~f=part => (part, typed))
+        | _ => None
+        };
+      let steps =
+        List.length(node.steps) >= t.depth
+          ? []
+          : (
+              switch (selected) {
+              | Some(_) => selected
+              | None =>
+                differing(compared, t.wanted)
+                |> Option.map(~f=((part, wanted)) =>
+                     (written(part), wanted)
+                   )
+              }
+            )
+            |> Option.value_map(
+                 ~default=[],
+                 ~f=candidates(goal, ~wanted=t.wanted, node),
+               );
+      loop({
+        ...t,
+        expanding: Some((node, steps)),
+        frontier: rest,
+      });
+    | (Searching, Some((_, [])) | None, []) =>
+      switch (t.next) {
+      | [] => {
+          ...t,
+          status: NotFound,
+        }
+      | next =>
+        loop({
+          ...t,
+          expanding: None,
+          frontier: List.rev(next),
+          next: [],
+        })
+      }
+    };
+  loop(search);
+};
+
+/* What the box lists under itself: the goal each use of a rule would
+ * give. With a rule named, every use of that rule; otherwise every use of
+ * any rule. With part of the goal selected, only the uses inside it. Run
+ * in slices, as the search is. */
+module Suggestions = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type suggestion = {
+    step: Proof.t,
+    /* The part of the goal it acts on. */
+    part: Exp.t,
+    /* The goal it gives. */
+    result: Exp.t,
+  };
+
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    rule: option(string),
+    /* The selected part, by its id in the written goal. */
+    at: option(Id.t),
+    /* The uses not yet checked, None until they are listed. */
+    pending: option(list((Exp.t, Proof.t))),
+    found: list(suggestion),
+  };
+
+  let start = (~rule: option(string), ~at: option(Id.t)): t => {
+    rule,
+    at,
+    pending: None,
+    found: [],
+  };
+
+  let is_done = (t: t): bool => t.pending == Some([]);
+
+  let run = (~continue_: unit => bool, goal: Picker.Goal.t, t: t): t => {
+    let rec loop = (t: t) =>
+      switch (t.pending) {
+      | Some([]) => t
+      | _ when !continue_() => t
+      | None =>
+        let p = Prepared.mk(goal.written);
+        loop({
+          ...t,
+          pending:
+            Some(
+              rule_uses(
+                ~only=t.rule,
+                ~keep=(_, _) => true,
+                goal,
+                p,
+                Prepared.parts(
+                  p,
+                  Option.bind(t.at, ~f=id => Exp.find_by_id(id, goal.written))
+                  |> Option.value(~default=goal.written),
+                ),
+              ),
+            ),
+        });
+      | Some([(part, step), ...rest]) =>
+        let found =
+          switch (Picker.outgoing(goal, goal.written, step)) {
+          | Some(result) =>
+            t.found
+            @ [
+              {
+                step,
+                part,
+                result,
+              },
+            ]
+          | None => t.found
+          };
+        loop({
+          ...t,
+          pending: Some(rest),
+          found,
+        });
+      };
+    loop(t);
+  };
+};
+
+/* The rules the box knows by name: the scope's facts and theorems, then
+ * the builtin axioms. */
+let names =
+    (goal: Picker.Goal.t)
+    : list(
+        (
+          string,
+          [
+            | `Scope
+            | `Axiom
+          ],
+        ),
+      ) => {
+  let (scope, axioms) = Picker.scope_and_axioms(goal.ctx);
+  let named = (kind, entries) =>
+    entries
+    |> List.filter(~f=(entry: ProofCtx.entry) =>
+         !entry.is_captured && !entry.is_shadowed
+       )
+    |> List.map(~f=(entry: ProofCtx.entry) => (entry.name, kind));
+  named(`Scope, scope) @ named(`Axiom, axioms);
+};
+
+/* What the box lists under itself. Typing the start of a name lists the
+ * names it completes to; a name in full, or any other text, lists the rules' uses. */
+[@deriving (show({with_path: false}), sexp, yojson)]
+type item =
+  | Complete(string)
+  | Use(Suggestions.suggestion)
+  /* The steps the search found to the typed goal (listed by the box, not
+   * by `items`). */
+  | Reach(list(Proof.t));
+
+let items =
+    (
+      goal: Picker.Goal.t,
+      ~typed_name: option(string),
+      suggestions: option(Suggestions.t),
+    )
+    : list(item) => {
+  let completions =
+    switch (typed_name) {
+    | Some(start) =>
+      names(goal)
+      |> List.map(~f=fst)
+      |> List.filter(~f=name =>
+           !String.equal(name, start)
+           && String.length(name) > String.length(start)
+           && String.equal(
+                String.sub(name, ~pos=0, ~len=String.length(start)),
+                start,
+              )
+         )
+      |> ListUtil.dedup_f(String.equal)
+    | None => []
+    };
+  switch (completions, suggestions) {
+  | ([_, ..._], _) => List.map(~f=name => Complete(name), completions)
+  | ([], Some(s)) => List.map(~f=use => Use(use), s.found)
+  | ([], None) => []
+  };
+};
+
+/* `steps`, taken one after another from `goal`, with each focus's
+ * selector generalized as the stepper's own picks are (`Picker.Goal.target`):
+ * as much of it replaced by `$e` as still selects the same part of the
+ * goal the focus starts from. */
+let generalized = (goal: Picker.Goal.t, steps: list(Proof.t)): list(Proof.t) => {
+  let statics = Picker.Goal.statics(goal);
+  let env = Picker.Goal.env(goal);
+  let generalize = (from: Exp.t, step: Proof.t): Proof.t =>
+    switch (step.term) {
+    | Focus({ordinal, selector, body}) =>
+      let index =
+        (
+          ordinal
+          |> Option.map(~f=Annotated.term_of)
+          |> Option.value(~default=1)
+        )
+        - 1;
+      switch (
+        Occurrence.nth_env_target(~statics, ~env, selector, index, from)
+      ) {
+      | Some(part) =>
+        let (selector, index) =
+          Occurrence.generalize(
+            ~statics,
+            ~env,
+            ~index,
+            selector,
+            Exp.rep_id(part),
+            from,
+          );
+        Proof.fresh(Picker.Terms.focus(~selector, ~index, body));
+      | None => step
+      };
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_)
+    | Seq(_)
+    | Parens(_)
+    | EvalStep
+    | AxiomStep(_)
+    | Forall(_) => step
+    };
+  let (_, written) =
+    List.fold_left(
+      ~f=
+        ((from, written), step) => {
+          let step =
+            Option.value_map(from, ~default=step, ~f=from =>
+              generalize(from, step)
+            );
+          let next =
+            Option.bind(from, ~f=from => Picker.outgoing(goal, from, step));
+          (next, written @ [step]);
+        },
+      ~init=(Some(goal.written), []),
+      steps,
+    );
+  written;
+};
+
+/* Writing at a hole with steps after it, as in `?; from 1 + 4 do step
+ * end`. A hole passes its goal through, so those steps were written
+ * against the hole's goal, and steps written in the hole change the goal
+ * they act on. The steps are written in place of the hole when every
+ * step after it that checks still checks once they are taken. Otherwise
+ * the search looks for steps back to the hole's goal: found, they are
+ * written too; not found, the hole stays
+ * after the written steps, marking the gap still to bridge. */
+module Bridge = {
+  /* The steps after `hole` in its chain in `proof`. */
+  let steps_after = (proof: Proof.t, hole: Proof.t): list(Proof.t) => {
+    let rec chain = (p: Proof.t): list(Proof.t) =>
+      switch (StepperRows.split(p)) {
+      | (head, Some(rest)) => [head, ...chain(rest)]
+      | (head, None) => [head]
+      };
+    let found = ref(None);
+    let _: Proof.t =
+      Proof.map_term(
+        ~f_proof=
+          (continue, p) => {
+            switch (p.term, found^) {
+            | (Seq(_), None) =>
+              let steps = chain(p);
+              switch (
+                List.findi(steps, ~f=(_, s) =>
+                  Id.equal(Proof.rep_id(s), Proof.rep_id(hole))
+                )
+                |> Option.map(~f=fst)
+              ) {
+              | Some(i) => found := Some(List.drop(steps, i + 1))
+              | None => ()
+              };
+            | _ => ()
+            };
+            continue(p);
+          },
+        proof,
+      );
+    Option.value(found^, ~default=[]);
+  };
+
+  /* Bounds the search a write runs before the write lands. */
+  let max_checks = 40;
+
+  let rec is_rewrite = (step: Proof.t) =>
+    switch (step.term) {
+    | EvalStep
+    | AxiomStep(_) => true
+    | Focus({body, _})
+    | Parens(body) => is_rewrite(StepperRows.unparen(body))
+    | EmptyHole
+    | Invalid(_)
+    | MultiHole(_)
+    | Seq(_)
+    | Forall(_) => false
+    };
+
+  /* What writing `steps` at `row`, whose goal is `goal`, writes: the steps
+   * alone, unless `row` is a hole with a step after it in `proof`. */
+  let steps =
+      (
+        ~proof: Proof.t,
+        goal: Picker.Goal.t,
+        row: StepperRows.t,
+        steps: list(Proof.t),
+      )
+      : list(Proof.t) => {
+    let seq = steps =>
+      switch (List.rev(steps)) {
+      | [] => None
+      | [last, ...earlier] =>
+        Some(
+          List.fold_left(
+            ~f=(rest, step) => Proof.fresh(Seq(step, rest)),
+            ~init=last,
+            earlier,
+          ),
+        )
+      };
+    let after =
+      row.kind == Hole && List.for_all(~f=is_rewrite, steps)
+        ? seq(steps_after(proof, row.step)) : None;
+    switch (after, seq(steps)) {
+    | (Some(after), Some(written)) =>
+      let marked = proof =>
+        Picker.Program.checked(
+          goal.program,
+          ~scope=goal.ctx,
+          ~goal=goal.written,
+          proof,
+        )
+        |> ProofMap.error_ids;
+      let before = marked(after);
+      let still_checks =
+        List.for_all(marked(Proof.fresh(Seq(written, after))), ~f=id =>
+          List.mem(before, id, ~equal=Id.equal)
+        );
+      switch (Picker.outgoing(goal, goal.written, written)) {
+      | _ when still_checks => steps
+      | Some(reached) =>
+        let from =
+          Picker.Goal.mk(
+            ~settings=goal.settings,
+            ~program=goal.program,
+            ~ctx=goal.ctx,
+            reached,
+          );
+        let checks = ref(0);
+        let search =
+          run(
+            ~continue_=
+              () => {
+                incr(checks);
+                checks^ <= max_checks;
+              },
+            from,
+            start(from, ~selected=None, ~wanted=goal.written),
+          );
+        switch (search.status) {
+        | Found(more) => steps @ more
+        | Searching
+        | NotFound => steps @ [Proof.fresh(EmptyHole)]
+        };
+      | None => steps @ [Proof.fresh(EmptyHole)]
+      };
+    | (None, _)
+    | (_, None) => steps
+    };
+  };
+};
```

</details>

<details>
<summary><code>test/evaluator/Test_StepSearch.re</code> · Search tests.</summary>

<!-- changetour:hunk file="test/evaluator/Test_StepSearch.re" summary="Search tests." baseBlob="db6da2374218c00e2a3a767e9a57efb0facd1829" -->

```diff
@@ -0,0 +1,571 @@
+open Alcotest;
+open Language;
+open Haz3lcore;
+open Poly;
+
+module Fixture = Test_StepperView.Fixture;
+module Picker = Web.StepperPicker;
+module Search = Web.StepSearch;
+
+let first = Test_StepperView.first;
+let body = Test_StepperView.body;
+let written = Test_StepperView.written;
+
+/* The goal of the theorem's first row, or of its first row inside the
+ * first row's body. */
+let goal = (~settings=Test_StepperView.settings, ~inside=false, src) => {
+  let f = Fixture.mk(~settings, src);
+  let row = first(f.rows);
+  Fixture.goal(f, inside ? first(body(row)) : row);
+};
+
+/* `text` typed into the row's write box: elaborated in the goal's scope,
+ * as the box does. */
+let typed = (goal: Picker.Goal.t, text: string): Exp.t =>
+  switch (Parser.to_zipper(~root=Exp, text)) {
+  | Some(z) =>
+    Web.CodeEditable.Model.mk(Editor.Model.mk(z, ~root=Exp))
+    |> Web.StepperView.Update.calculate_box(
+         ~settings=Test_StepperView.settings,
+         goal,
+       )
+    |> Web.CodeEditable.Model.get_statics
+    |> (statics => statics.elaborated)
+  | None => Alcotest.fail("can't parse " ++ text)
+  };
+
+let search = (goal, text) =>
+  Search.run(
+    ~continue_=() => true,
+    goal,
+    Search.start(goal, ~selected=None, ~wanted=typed(goal, text)),
+  );
+
+/* The steps found, each as written, or None if there are none. */
+let found = (s: Search.t): option(list(string)) =>
+  switch (s.status) {
+  | Found(steps) => Some(List.map(~f=written, steps))
+  | NotFound => None
+  | Searching => Alcotest.fail("still searching")
+  };
+
+let steps = option(list(string));
+
+let arithmetic = "theorem t = (1 + 1) * 2 == 4 proof ? in t";
+
+let tests = (
+  "StepSearch",
+  [
+    test_case(
+      "a step on either operand is found",
+      `Quick,
+      () => {
+        let g = goal("theorem t = (1 + 2) * (3 + 4) == 21 proof ? in t");
+        check(
+          steps,
+          "left",
+          Some(["from (1 + 2) do step end"]),
+          found(search(g, "3 * (3 + 4) == 21")),
+        );
+        check(
+          steps,
+          "right",
+          Some(["from (3 + 4) do step end"]),
+          found(search(g, "(1 + 2) * 7 == 21")),
+        );
+      },
+    ),
+    test_case(
+      "under `use Nat`, the box's text is read as the program's is",
+      `Quick,
+      () => {
+        /* A `+` typed in the box is a Nat's, as the goal's is, so the goal
+         * one step on is the goal typed. */
+        let g =
+          goal(
+            "use Nat in theorem t = forall n: Nat -> n + (1 + 1) == n + 2 proof ? in 0",
+          );
+        check(
+          steps,
+          "a step",
+          Some(["from (1 + 1) do step end"]),
+          found(search(g, "n + 2 == n + 2")),
+        );
+      },
+    ),
+    test_case(
+      "a refuted theorem isn't offered as a rule, an unfinished one is",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            "theorem refuted = 1 + 1 == 3 proof from 1 + 1 do step end; step in "
+            ++ "theorem unfinished = 2 * 2 == 5 proof ? in "
+            ++ "theorem t = (1 + 1) * (2 * 2) == 4 proof ? in t",
+          );
+        let names = List.map(~f=fst, Search.names(g));
+        check(
+          bool,
+          "refuted named",
+          false,
+          List.mem(names, "refuted", ~equal=String.equal),
+        );
+        check(
+          bool,
+          "unfinished named",
+          true,
+          List.mem(names, "unfinished", ~equal=String.equal),
+        );
+        check(
+          steps,
+          "refuted used",
+          None,
+          found(search(g, "3 * (2 * 2) == 4")),
+        );
+        check(
+          bool,
+          "unfinished used",
+          true,
+          found(search(g, "(1 + 1) * 5 == 4")) != None,
+        );
+      },
+    ),
+    test_case("a typed negative number is the number a step gives", `Quick, () =>
+      check(
+        steps,
+        "steps",
+        Some(["from 0 - 5 do step end"]),
+        found(
+          search(
+            goal("theorem t = 0 - 5 + 2 == 0 - 3 proof ? in t"),
+            "-5 + 2 == 0 - 3",
+          ),
+        ),
+      )
+    ),
+    test_case(
+      "the steps found are written with their selectors generalized",
+      `Quick,
+      () => {
+        let g = goal(arithmetic);
+        switch (search(g, "4 == 4").status) {
+        | Found(steps) =>
+          check(
+            list(string),
+            "steps",
+            ["from ($e + $e) do step end", "from $e * $e do step end"],
+            List.map(~f=written, Search.generalized(g, steps)),
+          )
+        | Searching
+        | NotFound => Alcotest.fail("no steps found")
+        };
+      },
+    ),
+    test_case(
+      "at a hole with a step after it, a write keeps the hole unless that step still checks",
+      `Quick,
+      () => {
+        /* `from 1 + 4 do step end`, written in the hole. */
+        let step =
+          Proof.fresh(
+            Picker.Terms.focus(
+              ~selector=Test_Evaluator_Prelude.parse_exp("1 + 4"),
+              ~index=0,
+              Proof.fresh(EvalStep),
+            ),
+          );
+        let bridged = src => {
+          let f = Fixture.mk(src);
+          let row = first(f.rows);
+          Search.Bridge.steps(
+            ~proof=f.theorem.proof,
+            Fixture.goal(f, row),
+            row,
+            [step],
+          )
+          |> List.map(~f=written);
+        };
+        check(
+          list(string),
+          "the step after still checks",
+          ["from 1 + 4 do step end"],
+          bridged("theorem t = 1 + 4 == 5 proof ?; step in t"),
+        );
+        check(
+          list(string),
+          "it doesn't, and nothing leads back",
+          ["from 1 + 4 do step end", "?"],
+          bridged(
+            "theorem t = 1 + 4 == 5 proof ?; from 1 + 4 do step end in t",
+          ),
+        );
+      },
+    ),
+    test_case(
+      "at a hole, a write keeps the hole when any later step of its chain stops checking",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "theorem t = 1 + 4 == 5 && 2 + 3 == 5 proof ?; from 1 + 4 do step end; from 2 + 3 do step end in t",
+          );
+        let row = first(f.rows);
+        let step =
+          Proof.fresh(
+            Picker.Terms.focus(
+              ~selector=Test_Evaluator_Prelude.parse_exp("2 + 3"),
+              ~index=0,
+              Proof.fresh(EvalStep),
+            ),
+          );
+        check(
+          list(string),
+          "the step after the next is left without its part",
+          ["from 2 + 3 do step end", "?"],
+          Search.Bridge.steps(
+            ~proof=f.theorem.proof,
+            Fixture.goal(f, row),
+            row,
+            [step],
+          )
+          |> List.map(~f=written),
+        );
+      },
+    ),
+    test_case(
+      "one eval step reaches the typed goal, written where the checker takes it",
+      `Quick,
+      () => {
+        let g = goal(arithmetic);
+        check(
+          steps,
+          "steps",
+          Some(["from (1 + 1) do step end"]),
+          found(search(g, "2 * 2 == 4")),
+        );
+      },
+    ),
+    test_case(
+      "the fewest steps reaching it, one row each",
+      `Quick,
+      () => {
+        let g = goal(arithmetic);
+        check(
+          steps,
+          "two",
+          Some(["from (1 + 1) do step end", "from 2 * 2 do step end"]),
+          found(search(g, "4 == 4")),
+        );
+        check(
+          steps,
+          "to true",
+          Some([
+            "from (1 + 1) do step end",
+            "from 2 * 2 do step end",
+            "step",
+          ]),
+          found(search(g, "true")),
+        );
+      },
+    ),
+    test_case(
+      "a goal no step reaches is not found, and the goal itself takes no steps",
+      `Quick,
+      () => {
+        let g = goal(arithmetic);
+        check(steps, "unreachable", None, found(search(g, "5 == 5")));
+        check(
+          steps,
+          "itself",
+          Some([]),
+          found(search(g, "(1 + 1) * 2 == 4")),
+        );
+      },
+    ),
+    test_case(
+      "a fact rewrites where it applies, in either direction",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            ~inside=true,
+            "theorem t = forall x -> x == 1 ==> x + 0 == 1 proof assume h = x == 1 => ? in t",
+          );
+        check(
+          steps,
+          "forward",
+          Some(["from x do rewrite h end end"]),
+          found(search(g, "1 + 0 == 1")),
+        );
+        check(
+          steps,
+          "backward",
+          Some(["from 1 do rewriteleft h end end"]),
+          found(search(g, "x + 0 == x")),
+        );
+      },
+    ),
+    test_case(
+      "a rule that only wraps a part, as `rewriteleft not_not` turns b into !!b, isn't tried",
+      `Quick,
+      () =>
+      check(
+        steps,
+        "steps",
+        None,
+        found(search(goal(arithmetic), "!!((1 + 1) * 2 == 4)")),
+      )
+    ),
+    test_case(
+      "a theorem in scope rewrites to the typed goal, whose definitions inline with binders renamed",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk(
+            "let rev = fun xs -> case xs | [] => [] | y :: ys => rev(ys) @ [y] end in theorem rev_app = forall (xs : [Int]) -> forall (ys : [Int]) -> rev(xs @ ys) == rev(ys) @ rev(xs) proof ? in theorem t = forall (xs : [Int]) -> forall (ys : [Int]) -> rev(xs @ ys) == rev(ys) @ rev(xs) proof ? in t",
+          );
+        check(
+          steps,
+          "steps",
+          Some(["from rev(xs @ ys) do rewrite rev_app end end"]),
+          found(
+            search(
+              Fixture.goal(f, first(f.rows)),
+              "rev(ys) @ rev(xs) == rev(ys) @ rev(xs)",
+            ),
+          ),
+        );
+      },
+    ),
+    test_case(
+      "reflexivity closes an equation of equals",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            "let f = fun x -> x in theorem t = forall (xs : [Int]) -> f(xs) == f(xs) proof ? in t",
+          );
+        check(
+          steps,
+          "steps",
+          Some(["rewrite refl end"]),
+          found(search(g, "true")),
+        );
+      },
+    ),
+    test_case(
+      "typing into a row's box starts a search, its slices find the steps, and they are written one row each",
+      `Quick,
+      () => {
+        let f =
+          Fixture.mk("theorem t = [1 + 1, 2 * 3] == [2, 6] proof ? in t");
+        let row = first(f.rows);
+        let f =
+          Fixture.act(
+            f,
+            (row.key, BoxEditor(Perform(Paste("[2, 6] == [2, 6]")))),
+          );
+        let box = (f: Fixture.t) =>
+          switch (Fixture.local(f, row).box) {
+          | Some(box) => box
+          | None => Alcotest.fail("no box")
+          };
+        let rec slices = (n, f: Fixture.t) =>
+          switch (box(f).search) {
+          | Some({status: Searching, _}) when n < 100 =>
+            slices(
+              n + 1,
+              Fixture.act(f, (row.key, SearchSlice(box(f).generation))),
+            )
+          | Some(search) => search
+          | None => Alcotest.fail("no search started")
+          };
+        let search = slices(0, f);
+        check(
+          steps,
+          "found",
+          Some(["from 2 * 3 do step end", "from 1 + 1 do step end"]),
+          found(search),
+        );
+        switch (search.status) {
+        | Found(found) =>
+          switch (Picker.write_steps(row, found)) {
+          | Some(ProofPatch({replacement, _})) =>
+            check(
+              string,
+              "in place of the hole",
+              "from 2 * 3 do step end; from 1 + 1 do step end",
+              written(replacement),
+            )
+          | _ => Alcotest.fail("not a proof patch")
+          }
+        | Searching
+        | NotFound => ()
+        };
+      },
+    ),
+    test_case(
+      "a rule named in full lists each of its uses, in each direction, with the goal it gives",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            ~inside=true,
+            "theorem t = forall x -> x == 1 ==> x + 0 == 1 proof assume h = x == 1 => ? in t",
+          );
+        let suggestions =
+          Search.Suggestions.run(
+            ~continue_=() => true,
+            g,
+            Search.Suggestions.start(~rule=Some("h"), ~at=None),
+          );
+        check(
+          list(pair(string, string)),
+          "uses",
+          [
+            ("from x do rewrite h end end", "1 + 0 == 1"),
+            ("from 1 do rewriteleft h end end", "x + 0 == x"),
+          ],
+          List.map(
+            ~f=
+              (use: Search.Suggestions.suggestion) =>
+                (written(use.step), Test_ProofMap.print_exp(use.result)),
+            suggestions.found,
+          ),
+        );
+        check(
+          bool,
+          "listed",
+          true,
+          List.length(
+            Search.items(g, ~typed_name=Some("h"), Some(suggestions)),
+          )
+          == 2,
+        );
+      },
+    ),
+    test_case(
+      "typing the start of a name lists the names in scope it completes to",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            ~inside=true,
+            "theorem t = forall x -> x == 1 ==> x + 0 == 1 proof assume hone = x == 1 => ? in t",
+          );
+        let completions = start =>
+          Search.items(g, ~typed_name=Some(start), None)
+          |> List.filter_map(~f=(item: Search.item) =>
+               switch (item) {
+               | Complete(name) => Some(name)
+               | Use(_)
+               | Reach(_) => None
+               }
+             );
+        check(list(string), "ho", ["hone"], completions("ho"));
+        check(
+          list(string),
+          "the axioms too",
+          ["nonzero_of_neg", "nonzero_of_pos", "nonzero_mul", "not_not"],
+          completions("no"),
+        );
+      },
+    ),
+    test_case(
+      "with part of the goal selected, the box's text is that part's replacement, and the uses listed are inside it",
+      `Quick,
+      () => {
+        let f = Fixture.mk("theorem t = 2 * (1 + 1) == 4 proof ? in t");
+        let row = first(f.rows);
+        let part =
+          Test_StepperView.Picking.node(Fixture.goal(f, row), "(1 + 1)");
+        let f =
+          Fixture.act(
+            f,
+            (row.key, Goal(Select(Term(Id(Exp.rep_id(part), Right))))),
+          );
+        let f = Fixture.act(f, (row.key, BoxEditor(Perform(Paste("2")))));
+        let box = (f: Fixture.t) =>
+          switch (Fixture.local(f, row).box) {
+          | Some(box) => box
+          | None => Alcotest.fail("no box")
+          };
+        let rec slices = (n, f: Fixture.t) =>
+          Web.StepperView.Model.running(box(f)) && n < 100
+            ? slices(
+                n + 1,
+                Fixture.act(f, (row.key, SearchSlice(box(f).generation))),
+              )
+            : box(f);
+        let box = slices(0, f);
+        check(
+          steps,
+          "found",
+          Some(["from (1 + 1) do step end"]),
+          Option.bind(box.search, ~f=s => found(s)),
+        );
+        check(
+          bool,
+          "the uses are looked for inside the part",
+          true,
+          Option.bind(box.suggestions, ~f=(s: Search.Suggestions.t) => s.at)
+          != None,
+        );
+      },
+    ),
+    test_case(
+      "run in slices, the search finds what it finds in one go",
+      `Quick,
+      () => {
+        let g = goal(arithmetic);
+        let wanted = typed(g, "true");
+        /* One candidate per slice. */
+        let rec slices = (n, s: Search.t) =>
+          switch (s.status) {
+          | Searching =>
+            let budget = ref(1);
+            slices(
+              n + 1,
+              Search.run(
+                ~continue_=
+                  () => {
+                    budget := budget^ - 1;
+                    budget^ >= 0;
+                  },
+                g,
+                s,
+              ),
+            );
+          | Found(_)
+          | NotFound => (n, s)
+          };
+        let (n, s) = slices(0, Search.start(g, ~selected=None, ~wanted));
+        check(bool, "several slices", true, n > 1);
+        check(steps, "steps", found(search(g, "true")), found(s));
+      },
+    ),
+    test_case(
+      "typing nat_ completes to the Nat rules",
+      `Quick,
+      () => {
+        let g =
+          goal(
+            "use Nat in theorem t = forall (m : Nat) -> (m + 1 == 0) == false proof ? in t",
+          );
+        check(
+          list(string),
+          "completions",
+          ["nat_add_sub", "nat_succ_ne_zero"],
+          Search.items(g, ~typed_name=Some("nat_"), None)
+          |> List.filter_map(~f=(item: Search.item) =>
+               switch (item) {
+               | Complete(name) => Some(name)
+               | Use(_)
+               | Reach(_) => None
+               }
+             ),
+        );
+      },
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/Test_ListCaseStep.re</code> · A `step` past a silent lookup is offered at the call.</summary>

<!-- changetour:hunk file="test/Test_ListCaseStep.re" summary="A `step` past a silent lookup is offered at the call." baseBlob="99c6ce305d25077057232fbd5ac6cce32653ab14" -->

```diff
@@ -0,0 +1,202 @@
+open Alcotest;
+open Language;
+open Poly;
+
+/* In `all_lists(xs) == true` the stepper's only step is the lookup of
+ * `all_lists`, which the checker's `step` passes through silently. The
+ * stepper offers the step the checker takes at `all_lists(xs)` instead,
+ * and taking it writes a `step` step that checks. */
+
+module Rows = Web.StepperRows;
+module Picker = Web.StepperPicker;
+module Fixture = Test_StepperView.Fixture;
+
+let all_lists = {|let all_lists = fun (xs : [Int]) ->
+  case xs
+  | [] => true
+  | _ :: t => all_lists(t)
+  end
+in
+|};
+
+let every =
+  all_lists
+  ++ "theorem every = forall (xs : [Int]) -> all_lists(xs) == true proof ? in 0";
+
+let every_by_cases =
+  all_lists
+  ++ "theorem every = forall (xs : [Int]) -> all_lists(xs) == true "
+  ++ "proof induction xs | [] => ? | x :: t => ? end in 0";
+
+let both_nil =
+  all_lists ++ "theorem both = all_lists([]) == all_lists([]) proof ? in 0";
+
+/* The goal of a theorem's first row. */
+let first_goal = (f: Fixture.t): Picker.Goal.t =>
+  Fixture.goal(f, Test_StepperView.first(f.rows));
+
+let offered = (goal: Picker.Goal.t): list(EvaluatorStep.step) =>
+  List.filter_map(
+    ~f=
+      (offer: Picker.EvalSteps.offer) =>
+        switch (offer.kind) {
+        | Evaluation(step) => Some(step)
+        | Contraction => None
+        },
+    goal.eval_steps,
+  );
+
+/* What taking the `n`-th offered step writes, checking that it is `step`
+ * focused on `exp`: the focus's selector, printed, and the 0-based index
+ * of its match. */
+let written_focus = (goal: Picker.Goal.t, n, ~exp: string): (string, int) =>
+  switch (Picker.take_step(goal, n)) {
+  | Some({at: Some({node, selector, index}), step: {term: EvalStep, _}}) =>
+    check(string, "focuses on", exp, Test_ProofMap.print_exp(node));
+    (Test_ProofMap.print_exp(selector), index);
+  | Some(_) => Alcotest.fail("taking the step writes something else")
+  | None => Alcotest.fail("taking the step writes nothing")
+  };
+
+/* `from <exp> at <n> do step end`, for the match with 0-based `idx`. */
+let focused_eval = (~exp, ~idx) =>
+  "from "
+  ++ exp
+  ++ (idx == 0 ? "" : " at " ++ string_of_int(idx + 1))
+  ++ " do step end";
+
+let replace_once = (~sub, ~by, s) =>
+  switch (Str.search_forward(Str.regexp_string(sub), s, 0)) {
+  | i =>
+    String.sub(s, ~pos=0, ~len=i)
+    ++ by
+    ++ String.sub(
+         s,
+         ~pos=i + String.length(sub),
+         ~len=String.length(s) - i - String.length(sub),
+       )
+  | exception Stdlib.Not_found => Alcotest.fail("no " ++ sub)
+  };
+
+let check_entry = (entry: ProofMap.entry, ~outgoing: option(string)) => {
+  check(
+    list(string),
+    "the written step checks",
+    [],
+    List.map(~f=ProofMark.show, entry.marks),
+  );
+  Option.iter(
+    ~f=
+      expected =>
+        check(
+          string,
+          "outgoing goal",
+          expected,
+          Test_ProofMap.print_exp(
+            Test_ProofMap.require_exp("no outgoing goal", entry.outgoing),
+          ),
+        ),
+    outgoing,
+  );
+};
+
+/* Writes `step` focused on the `idx`-th `exp` as the theorem's proof and
+ * checks it. */
+let check_written_proof = (src, ~exp, ~idx, ~outgoing) => {
+  let src =
+    replace_once(
+      ~sub="proof ?",
+      ~by="proof " ++ focused_eval(~exp, ~idx),
+      src,
+    );
+  let (state, _, elab) =
+    Test_ProofMap.eval_with_proof(Test_Evaluator_Prelude.parse_exp(src));
+  check_entry(Test_ProofMap.proof_entry(state, elab), ~outgoing);
+};
+
+let test_offers_the_checker_step = () => {
+  let goal = first_goal(Fixture.mk(~name="every", every));
+  let steps = offered(goal);
+  check(
+    bool,
+    "offers a step other than a lookup",
+    true,
+    List.exists(
+      ~f=s => EvaluatorStep.get_step_kind(s) != Transition.VarLookup,
+      steps,
+    ),
+  );
+  let highlighted = id =>
+    Haz3lcore.TermData.root_tile(id, goal.editor.editor.syntax.term_data)
+    != None;
+  check(
+    bool,
+    "every offered step highlights a tile of the row",
+    true,
+    steps != [] && List.for_all(~f=highlighted, Picker.Goal.step_ids(goal)),
+  );
+};
+
+let test_taking_it_writes_a_checked_step = () => {
+  let goal = first_goal(Fixture.mk(~name="every", every));
+  switch (offered(goal)) {
+  | [_] =>
+    let (selector, idx) = written_focus(goal, 0, ~exp="all_lists(xs)");
+    check(int, "at index", 0, idx);
+    check_written_proof(every, ~exp=selector, ~idx, ~outgoing=None);
+  | steps =>
+    Alcotest.fail(string_of_int(List.length(steps)) ++ " steps offered")
+  };
+};
+
+/* One step per side, each highlighting its side and writing the index
+ * under which the checker reduces that side. */
+let test_each_occurrence_writes_its_index = () => {
+  let goal = first_goal(Fixture.mk(~name="both", both_nil));
+  check(int, "one step per side", 2, List.length(offered(goal)));
+  let (left, right) =
+    switch (Exp.term_of(goal.written)) {
+    | BinOp(Poly(Equals), l, r) => (l, r)
+    | _ => Alcotest.fail("not an == goal")
+    };
+  let check_side = (side: Exp.t, ~outgoing) =>
+    switch (
+      List.findi(Picker.Goal.step_ids(goal), ~f=(_, id) =>
+        Id.equal(id, Exp.rep_id(side))
+      )
+      |> Option.map(~f=fst)
+    ) {
+    | Some(n) =>
+      let (selector, idx) = written_focus(goal, n, ~exp="all_lists([])");
+      check_written_proof(
+        both_nil,
+        ~exp=selector,
+        ~idx,
+        ~outgoing=Some(outgoing),
+      );
+    | None => Alcotest.fail("no step highlights " ++ Exp.show(side))
+    };
+  check_side(left, ~outgoing="true == all_lists([])");
+  check_side(right, ~outgoing="all_lists([]) == true");
+};
+
+let tests = (
+  "ListCaseStep",
+  [
+    test_case(
+      "a goal applying a let-bound function offers the checker's step",
+      `Quick,
+      test_offers_the_checker_step,
+    ),
+    test_case(
+      "taking it writes an eval step that checks",
+      `Quick,
+      test_taking_it_writes_a_checked_step,
+    ),
+    test_case(
+      "equal occurrences each write their own index",
+      `Quick,
+      test_each_occurrence_writes_its_index,
+    ),
+  ],
+);
```

</details>

<details>
<summary><code>test/Test_NegativeSelector.re</code> · No `step` whose selector holds a negative number.</summary>

<!-- changetour:hunk file="test/Test_NegativeSelector.re" summary="No `step` whose selector holds a negative number." baseBlob="87c599f4243ff584128f44a69cb0def777bf9a48" -->

```diff
@@ -0,0 +1,151 @@
+open Alcotest;
+open Language;
+open Poly;
+
+/* Evaluation produces negative numbers that source can't spell: `-5`
+ * written out reads back as a negation. So the stepper doesn't offer, or
+ * write, a `step` step whose selector holds one; the checker could never
+ * find it. Each program's first step produces a negative number, and the
+ * hole after it is the row under test. */
+
+module Picker = Web.StepperPicker;
+
+/* The goal of the hole after the program's first step. */
+let hole_goal = (src: string): Picker.Goal.t => {
+  let f = Test_StepperView.Fixture.mk(src);
+  switch (
+    List.find(
+      ~f=(row: Web.StepperRows.t) => row.kind == Hole,
+      Test_StepperView.Fixture.all(f),
+    )
+  ) {
+  | Some(row) => Test_StepperView.Fixture.goal(f, row)
+  | None => Alcotest.fail("no hole row")
+  };
+};
+
+/* What each offered step writes. */
+let written_targets = (goal: Picker.Goal.t): list((Exp.t, int)) =>
+  List.mapi(~f=(n, _) => Picker.take_step(goal, n), goal.eval_steps)
+  |> List.filter_map(
+       ~f=
+         fun
+         | Some(
+             {at: Some({selector, index, _}), step: {term: EvalStep, _}}: Picker.pick,
+           ) =>
+           Some((selector, index))
+         | _ => None,
+     );
+
+/* The checker's entry for `step` focused on the `idx`-th `selector`,
+ * written in the hole. */
+let check_written = (src, ~selector, ~idx): ProofMap.entry => {
+  let src =
+    Test_ListCaseStep.replace_once(
+      ~sub="; ? in 0",
+      ~by=
+        "; " ++ Test_ListCaseStep.focused_eval(~exp=selector, ~idx) ++ " in 0",
+      src,
+    );
+  let (state, _, elab) =
+    Test_ProofMap.eval_with_proof(Test_Evaluator_Prelude.parse_exp(src));
+  switch (Test_ProofMap.proof_of(elab).term) {
+  | Seq(_, second) =>
+    switch (
+      ProofMap.lookup(
+        Proof.rep_id(second),
+        EvaluatorState.get_proof_map(state),
+      )
+    ) {
+    | Some(entry) => entry
+    | None => Alcotest.fail("no entry for the written step")
+    }
+  | _ => Alcotest.fail("the proof is not two steps")
+  };
+};
+
+/* Only the side without a negative number is offered, and what it writes
+ * checks. */
+let offers_only = (src, ~spellable) => {
+  switch (written_targets(hole_goal(src))) {
+  | [(selector, idx)] =>
+    check(
+      string,
+      "the offered selector",
+      spellable,
+      Test_ProofMap.print_exp(selector),
+    );
+    check(
+      list(string),
+      "the written step checks",
+      [],
+      List.map(
+        ~f=ProofMark.show,
+        check_written(src, ~selector=spellable, ~idx).marks,
+      ),
+    );
+  | targets =>
+    Alcotest.fail(
+      "offered: "
+      ++ String.concat(
+           ~sep=", ",
+           List.map(~f=((e, _)) => Test_ProofMap.print_exp(e), targets),
+         ),
+    )
+  };
+};
+
+let negative_int = {|theorem t = (0 - 5) * 2 == 0 - 10 proof from 0 - 5 do step end; ? in 0|};
+
+let negative_float = {|theorem t = (0.0 -. 2.5) *. 2.0 ==. 0.0 -. 5.0 proof from 0.0 -. 2.5 do step end; ? in 0|};
+
+let test_stale_offer = () => {
+  let goal = hole_goal(negative_int);
+  let written = goal.written;
+  let env = Picker.Goal.env(goal);
+  let negative_side =
+    switch (Exp.term_of(written)) {
+    | BinOp(_, l, _) => l
+    | _ => Alcotest.fail("not an == goal")
+    };
+  let step =
+    switch (EvaluatorStep.get_status(~settings=CoreSettings.on, written, env)) {
+    | AvailableSteps(steps) =>
+      List.find_exn(steps, ~f=s =>
+        Id.equal(EvaluatorStep.get_step_id(s), Exp.rep_id(negative_side))
+      )
+    | AutoStep(_) => Alcotest.fail("the goal has a hidden step")
+    };
+  let stale = {
+    ...goal,
+    eval_steps: [
+      {
+        source: Exp.rep_id(negative_side),
+        kind: Evaluation(step),
+      },
+    ],
+  };
+  check(
+    bool,
+    "taking it writes nothing",
+    true,
+    Picker.take_step(stale, 0) == None,
+  );
+};
+
+let tests = (
+  "NegativeSelector",
+  [
+    test_case("a negative Int isn't quoted", `Quick, () =>
+      offers_only(negative_int, ~spellable="$e - $e")
+    ),
+    test_case("a negative Float isn't quoted", `Quick, () =>
+      offers_only(negative_float, ~spellable="$e -. $e")
+    ),
+    test_case(
+      "a stale offer quoting a negative number writes nothing",
+      `Quick,
+      test_stale_offer,
+    ),
+  ],
+);
```

</details>

`Test_StepperView`, the end-to-end suite for rows, the write box and patches, is too large for GitHub to show and is excluded below. The other stepper suites borrow its fixture.

## The cell stepper is a hidden theorem

Toggling a cell's stepper builds a hidden editor holding `theorem cell = ? proof ? in ?`, whose goal is the cell's elaborated program. Its proof is real syntax, so picking a step patches it and the checker checks it, as in any theorem. A new program starts the proof over. When evaluation fails, a banner above the stepper says the rows show the last successful evaluation.

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · `CellStepper`: the hidden theorem, checked against the cell's program.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="`CellStepper`: the hidden theorem, checked against the cell's program." baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -10,10 +10,114 @@ open Poly;
 
 /* This file follows conventions in [docs/ui-architecture.md] */
 
+/* The cell's stepper is the theorem stepper over a hidden editor holding
+ * `theorem cell = ? proof <steps> in ?`. Its proof is real syntax, so
+ * picking a step patches it, its sub-editors splice into it, and the
+ * checker checks it, as in a theorem. Its goal is the cell's elaborated
+ * program rather than the statement. */
+module CellStepper = {
+  [@deriving (show({with_path: false}), sexp, yojson)]
+  type t = {
+    goal: Exp.t,
+    editor: CodeEditable.Model.t,
+    /* The hidden editor changed since its proof was last checked. */
+    edited: bool,
+    proof_map: ProofMap.t,
+    stepper: StepperView.Model.t,
+  };
+
+  let init = (elab: Exp.t): t => {
+    let zipper =
+      Haz3lcore.Parser.to_zipper(~root=Exp, "theorem cell = ? proof ? in ?")
+      |> Option.value(~default=Haz3lcore.Zipper.init());
+    {
+      goal:
+        elab |> Substitution.in_exp(Builtins.env_init) |> Exp.replace_all_ids,
+      editor:
+        CodeEditable.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, zipper)),
+      edited: true,
+      proof_map: ProofMap.empty,
+      stepper: StepperView.Model.init,
+    };
+  };
+
+  let ctx =
+    SemanticCtx.of_ctx_and_env(
+      Builtins.ctx_init(None),
+      Builtins.closure_env,
+    );
+
+  let theorem_proof = (e: Exp.t): option(Proof.t) =>
+    switch (Exp.term_of(e)) {
+    | Theorem(_, _, proof, _) => Some(proof)
+    | _ => None
+    };
+
+  /* The proof as written. */
+  let proof = (cell: t): Proof.t =>
+    CodeEditable.Model.get_statics(cell.editor).term
+    |> theorem_proof
+    |> Option.value(~default=Proof.fresh(EmptyHole));
+
+  let calculate = (~settings: CoreSettings.t, cell: t): t =>
+    if (!cell.edited) {
+      cell;
+    } else {
+      let editor =
+        CodeEditable.Update.calculate(
+          ~settings,
+          ~is_edited=true,
+          ~stitch=x => x,
+          ~dynamics=Dynamics.Map.empty,
+          ~is_dynamic_term=false,
+          cell.editor,
+        );
+      let statics = CodeEditable.Model.get_statics(editor);
+      /* The checker checks the elaborated proof, which keeps the written
+       * proof's ids. */
+      let proof_map =
+        switch (
+          Option.bind(
+            Exp.find_by_id(Exp.rep_id(statics.term), statics.elaborated),
+            ~f=theorem_proof,
+          )
+        ) {
+        | Some(elaborated) =>
+          Evaluator.Proofs.check_proof(
+            ~statics=ProofStatics.of_info_map(statics.info_map),
+            ~ctx,
+            ~goal=cell.goal,
+            elaborated,
+          )
+        | None => ProofMap.empty
+        };
+      let cell = {
+        ...cell,
+        editor,
+        edited: false,
+        proof_map,
+      };
+      {
+        ...cell,
+        stepper:
+          StepperView.Update.calculate(
+            ~settings,
+            ~program={
+              info_map: statics.info_map,
+              typing: Ctx.empty,
+            },
+            StepperRows.chain(~proof_map, proof(cell)),
+            cell.stepper,
+          ),
+      };
+    };
+};
+
 module Model = {
   [@deriving (show({with_path: false}), sexp, yojson)]
   type display =
-    | Evaluation(Calc.saved(option((Exp.t, CodeSelectable.Model.t))));
+    | Evaluation(Calc.saved(option((Exp.t, CodeSelectable.Model.t))))
+    | Stepper(CellStepper.t);
 
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t = {
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -111,11 +224,18 @@ module Update = {
 
   [@deriving (show({with_path: false}), sexp, yojson)]
   type t =
+    | ToggleStepper
+    | StepperAction(StepperView.Update.t)
+    /* Edits to the cell stepper's hidden editor: a picked step, or typing
+     * in one of its sub-editors. */
+    | StepperPatch(Haz3lcore.EditorTransform.patch)
+    | StepperEditorAction(CodeEditable.Update.t)
     | EvalEditorAction(CodeSelectable.Update.t)
     /* Worker replies carry the generation of the request they answer. */
     | UpdateResult(int, ProgramResult.t(ProgramResult.inner))
     | UpdateStreamingEval(int, IncrEval.outbox(EvaluatorState.t))
-    | MergeStreamingEval(int, IncrEval.outbox(EvaluatorState.t));
+    | MergeStreamingEval(int, IncrEval.outbox(EvaluatorState.t))
+    | TheoremsAction(Theorems.Update.t);
 
   /* Whether a cell the user can't edit still takes this action: evaluation
      results arrive as these whether or not the cell is editable. Exhaustive on
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · Toggling the stepper and its patches.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="Toggling the stepper and its patches." baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -125,12 +245,75 @@ module Update = {
     | UpdateResult(_)
     | UpdateStreamingEval(_)
     | MergeStreamingEval(_) => true
-    | EvalEditorAction(_) => false
+    | ToggleStepper
+    | StepperAction(_)
+    | StepperPatch(_)
+    | StepperEditorAction(_)
+    | EvalEditorAction(_)
+    | TheoremsAction(_) => false
     };
 
   // Update is meant to make minimal changes to the model, and calculate will do the rest.
   let update = (~settings, action, model: Model.t): Updated.t(Model.t) => {
     switch (action, model) {
+    /* Toggling the stepper and its patches, from clicks in the stepper,
+     * leave the caret where it was, so they don't take the view back to
+     * it. */
+    | (ToggleStepper, {display: Stepper(_), _}) =>
+      {
+        ...model,
+        display: Evaluation(Calc.Pending),
+      }
+      |> Updated.return(~scroll=IfCaretVisible)
+    | (ToggleStepper, {display: Evaluation(_), _}) =>
+      let elab = model.elab |> Calc.get_saved(Exp.fresh(EmptyHole));
+      {
+        ...model,
+        display: Stepper(CellStepper.init(elab)),
+      }
+      |> Updated.return(~scroll=IfCaretVisible);
+    | (StepperAction(a), {display: Stepper(cell), _}) =>
+      let* stepper = StepperView.Update.update(~settings, a, cell.stepper);
+      {
+        ...model,
+        display:
+          Stepper({
+            ...cell,
+            stepper,
+          }),
+      };
+    | (StepperPatch(patch), {display: Stepper(cell), _}) =>
+      let zipper =
+        Haz3lcore.EditorTransform.apply_patch(
+          cell.editor.editor.state.zipper,
+          patch,
+        );
+      {
+        ...model,
+        display:
+          Stepper({
+            ...cell,
+            editor: {
+              ...cell.editor,
+              editor: Haz3lcore.Editor.Model.mk(~root=Exp, zipper),
+            },
+            edited: true,
+          }),
+      }
+      |> Updated.return(~scroll=IfCaretVisible);
+    | (StepperEditorAction(a), {display: Stepper(cell), _}) =>
+      let* editor = CodeEditable.Update.update(~settings, a, cell.editor);
+      {
+        ...model,
+        display:
+          Stepper({
+            ...cell,
+            editor,
+            edited: true,
+          }),
+      };
+    | (StepperAction(_) | StepperPatch(_) | StepperEditorAction(_), _) =>
+      model |> Updated.raise_invalid_action
     | (
         EvalEditorAction(a),
         {display: Evaluation(Calculated(Some((exp, editor)))), _},
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -587,7 +823,16 @@ module View = {
             ~attrs=[Attr.classes(["result", result_status_of(result)])],
             Option.to_list(code_view),
           ),
-        ],
+        ]
+        @ (
+          locked
+            ? []
+            : [
+              Widgets.toggle(~tooltip="Show Stepper", "s", false, _ =>
+                inject(ToggleStepper)
+              ),
+            ]
+        ),
       )
     );
   };
```

</details>

<details open>
<summary><code>src/web/app/editors/result/EvalResult.re</code> · The cell stepper's view, with the stale banner on evaluation failure.</summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" summary="The cell stepper's view, with the stale banner on evaluation failure." baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -608,10 +854,60 @@ module View = {
           ~signal,
           ~inject,
           ~selected=selected == Some(Evaluation()),
+          ~locked,
           model.result |> Calc.get_value,
           editor |> Calc.get_saved_exc(~print="result editor missing"),
         ),
       ]
+    | Stepper(cell) =>
+      let stepper_view =
+        StepperView.View.view(
+          ~globals,
+          ~selected=
+            switch (selected) {
+            | Some(Stepper(s)) => Some(s)
+            | _ => None
+            },
+          ~signal=
+            fun
+            | HideStepper => inject(ToggleStepper)
+            | MakeActive(s) => signal(MakeActive(Stepper(s)))
+            | ReturnToEditor => signal(ReturnToEditor),
+          ~inject=x => inject(StepperAction(x)),
+          ~is_toplevel=true,
+          ~edit_syntax=patch => inject(StepperPatch(patch)),
+          ~backing={
+            model: cell.editor,
+            inject: a => inject(StepperEditorAction(a)),
+          },
+          ~proof_map=cell.proof_map,
+          CellStepper.proof(cell),
+          cell.stepper,
+        );
+      /* The stepper renders from the last proof map / elaboration it saw,
+       * so on evaluation failure it silently shows stale rows; surface the
+       * failure above them. */
+      switch (model.result |> Calc.get_value) {
+      | ResultFail(err) => [
+          div(
+            ~attrs=[
+              Attr.classes(["cell-item", "cell-result", "stepper-stale"]),
+            ],
+            [
+              div(
+                ~attrs=[Attr.classes(["error-msg"])],
+                [text(error_msg(err))],
+              ),
+              div(
+                ~attrs=[Attr.classes(["stale-note"])],
+                [text("Steps below show the last successful evaluation.")],
+              ),
+            ],
+          ),
+          ...stepper_view,
+        ]
+      | _ => stepper_view
+      };
     };
 
   let test_status_icon_view =
```

</details>

<details open>
<summary><code>src/web/www/style/dynamics.css</code></summary>

<!-- changetour:hunk file="src/web/www/style/dynamics.css" baseBlob="15c720b4e0b3032365e661ace7402dff7dff7c54" -->

```diff
@@ -121,6 +121,19 @@
   color: var(--text-black);
 }
 
+/* Evaluation-failure banner shown above an open stepper: the stepper
+ * renders the last successful proof map, so mark it stale. */
+.cell-item.cell-result.stepper-stale {
+  background-color: var(--eval-exception);
+}
+
+.cell-item.cell-result.stepper-stale .stale-note {
+  padding: 0 0.25em 0.25em 0.25em;
+  font-style: italic;
+  font-size: 0.85em;
+  color: var(--BLACK);
+}
+
 .cell-result .icon:hover svg {
   animation: wobble 0.6s ease 0s 1 normal forwards;
   transform: scale(130%);
```

</details>

## Miscellaneous <!-- collapsed -->

`CachedSyntax.measured` and `CachedSyntax.segment` accessors and their callers, comments that now name the stepper or `EditorTransform` as the source of a `Parens`, and test registrations.

<details>
<summary><code>src/CLI/Cli.re</code></summary>

<!-- changetour:hunk file="src/CLI/Cli.re" baseBlob="19196e81157d4391a20ff5ecd4738be674cf15cd" -->

```diff
@@ -377,7 +377,7 @@ let probe_hazel = (auto: bool, many: bool, path: string): unit => {
             root_id,
             syntax.term_data,
             syntax.terms,
-            syntax.measured,
+            Haz3lcore.CachedSyntax.measured(syntax),
             info_map,
           )
         ) {
```

</details>

<details>
<summary><code>src/haz3lcore/CachedSyntax.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/CachedSyntax.re" baseBlob="5c47b62b00ee25cc8b099607777d3936b40143f4" -->

```diff
@@ -214,3 +222,6 @@ let calculate = (z: Zipper.t, info_map, dyn_map, ~elaborated=None, old: t) => {
       };
   };
 };
+
+let measured = (syntax: t) => syntax.measured;
+let segment = (syntax: t) => syntax.segment;
```

</details>

<details>
<summary><code>src/haz3lcore/Editor.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/Editor.re" baseBlob="7db5a8cf2534e5f68628d6a25c94c747327c469c" -->

```diff
@@ -168,7 +168,8 @@ module Update = {
       );
 
     /* 2. Record target column if moving up/down */
-    let state = update_col_target(~measured=syntax.measured, a, state);
+    let state =
+      update_col_target(~measured=CachedSyntax.measured(syntax), a, state);
 
     /* 3. Update the zipper */
     let+ zipper =
```

</details>

<details>
<summary><code>src/haz3lcore/pretty/ExpToSegment.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/pretty/ExpToSegment.re" baseBlob="d20f4f03da5398854ef957cd2aa62bf3decbf19b" -->

```diff
@@ -637,8 +637,8 @@ let rec parenthesize =
     Theorem(
       parenthesize_pat(p) |> paren_pat_at(Precedence.min),
       parenthesize(thm) |> paren_at(Precedence.min),
-      /* Steps that are built, not parsed, have expressions with no
-         Parens nodes, and need defensive ones too. */
+      /* Steps the stepper inserts are built, not parsed, so their
+         expressions have no Parens nodes and need defensive ones too. */
       parenthesize_proof(
         ~parenthesization,
         ~show_ascriptions,
```

</details>

<details>
<summary><code>src/language/dynamics/Evaluator.re</code></summary>

<!-- changetour:hunk file="src/language/dynamics/Evaluator.re" baseBlob="a1d61fd58a5f10ae33245d332c49976ac28467af" -->

```diff
@@ -178,7 +178,9 @@ module Proofs = {
   /* A theorem's proof checked in `scope`: the statement's outer `forall`s
    * are introduced first, so their variables enter the proof's context,
    * and the proof is checked against the rest, including any `==>`
-   * antecedents (which the proof introduces with `assume`). */
+   * antecedents (which the proof introduces with `assume`). The
+   * per-theorem stepper (`Theorems.re`) seeds its goal the same way, so
+   * the two agree. */
   let check_theorem =
       (~statics: ProofStatics.t, ~scope: SemanticCtx.t, ~statement, proof)
       : ProofMap.t => {
```

</details>

<details>
<summary><code>src/language/proof/Obligation.re</code></summary>

<!-- changetour:hunk file="src/language/proof/Obligation.re" baseBlob="18625fb275ed93040a3e43d18e07ba81c333eaa6" -->

```diff
@@ -15,7 +15,8 @@ type discharge =
   /* Discharged by syntactic lookup of an in-scope fact (a hypothesis),
    * identified by the fact's id. */
   | Remote(Id.t)
-  /* The goal was closed and evaluated to `true`. */
+  /* The goal was closed and evaluated to `true`, so the stepper can
+   * replay it. */
   | Evaluated
   | Pending;
 
```

</details>

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="c154ae983bb2032dcbbfe6eb083d8ef7f53a3388" -->

```diff
@@ -14,6 +14,9 @@ open Util;
  * disproven status also require a mark-free proof subtree
  * (`ProofMap.status_of_proof`).
  *
+ * The rewrite steps and binder peeling are
+ * shared with the UI stepper, so both compute a step the same way.
+ *
  * This module doesn't depend on the dynamics (`Transition`,
  * `Evaluator`): when the checker needs to take an evaluation step, it
  * calls the injected `step_fn`, which the evaluator supplies when it
```

</details>

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="c154ae983bb2032dcbbfe6eb083d8ef7f53a3388" -->

```diff
@@ -277,7 +280,8 @@ let bind = (ctx: SemanticCtx.t, p: Pat.t, ty: Typ.t): SemanticCtx.t =>
  * `Forall` proof form: the binder, its type and the body. */
 let rec peel_binder = (goal: Exp.t): option((Pat.t, Typ.t, Exp.t)) =>
   switch (goal |> Exp.term_of) {
-  /* A goal may parenthesize an inner binder. */
+  /* `EditorTransform` wraps a spliced sub-term in `Parens` whenever it
+   * shares a segment level with sibling pieces. */
   | Parens(inner) => peel_binder(inner)
   | Fun(p, body, t, _) =>
     let t = OptUtil.get(() => Typ.fresh(Unknown(Internal)), t);
```

</details>

<details>
<summary><code>src/language/proof/ProofCheck.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofCheck.re" baseBlob="c154ae983bb2032dcbbfe6eb083d8ef7f53a3388" -->

```diff
@@ -288,8 +292,8 @@ let rec peel_binder = (goal: Exp.t): option((Pat.t, Typ.t, Exp.t)) =>
 
 /* Introduce a theorem statement's outer binders: extend the semantic ctx
  * with each binder's variables, and return the remaining core goal,
- * which keeps any `==>` antecedents. Used by the evaluator to seed the
- * proof goal. */
+ * which keeps any `==>` antecedents. Used by the
+ * evaluator and the UI stepper to seed the proof goal. */
 let rec peel_stmt_binders =
         (ctx: SemanticCtx.t, goal: Exp.t): (SemanticCtx.t, Exp.t) =>
   switch (goal |> Exp.term_of) {
```

</details>

<details>
<summary><code>src/language/proof/ProofRule.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofRule.re" baseBlob="bc65361ce9d63a9ab7bbc25d0bdcf85850806d83" -->

```diff
@@ -32,7 +32,7 @@ type t = {
  * may retain `==>` antecedents. */
 let rec peel_binders = (exp: Exp.t): (list(Ctx.entry), Exp.t) =>
   switch (exp |> Exp.term_of) {
-  /* A parenthesized binder is still a binder. */
+  /* A `Parens` from an editor splice must not hide a binder. */
   | Parens(e) => peel_binders(e)
   | Forall(p, e) =>
     let bindings' =
```

</details>

<details>
<summary><code>src/language/proof/ProofSyntax.re</code></summary>

<!-- changetour:hunk file="src/language/proof/ProofSyntax.re" baseBlob="465423cf6872dc030f2068460ca4364faa002e5c" -->

```diff
@@ -1,5 +1,5 @@
 /* Small readers and conversions of the syntax proofs are written in,
- * shared by the checker and its definedness analyses. */
+ * shared by the checker, its definedness analyses and the UI stepper. */
 
 // Reading through wrappers
 
```

</details>

<details>
<summary><code>src/language/term/Proof.re</code></summary>

<!-- changetour:hunk file="src/language/term/Proof.re" baseBlob="eade5fc29c485eedcdb4be83d70c3017ca06c95d" -->

```diff
@@ -74,7 +74,7 @@ let children = (p: t): list(t) =>
   };
 
 /* Is any step of this proof a hole? Holes in a step's arguments don't
- * count. */
+ * count; see `args_have_hole`. */
 let rec has_hole = (p: t): bool =>
   switch (p.term) {
   | EmptyHole
```

</details>

<details>
<summary><code>src/web/app/common/ProjectorView.re</code></summary>

<!-- changetour:hunk file="src/web/app/common/ProjectorView.re" baseBlob="37d4dadb0621ab13acc8cd2fb4d94daebad9d711" -->

```diff
@@ -198,7 +198,8 @@ module Model = {
         ~editor_active: bool,
         ~elaborated: option(Language.Exp.t),
       ) => {
-    let {projectors, measured, term_data, selection_ids, _}: CachedSyntax.t = syntax;
+    let {projectors, term_data, selection_ids, _}: CachedSyntax.t = syntax;
+    let measured = CachedSyntax.measured(syntax);
     List.filter_map(
       ~f=
         ((id, _)) => {
```

</details>

<details>
<summary><code>src/web/app/common/RefractorView.re</code></summary>

<!-- changetour:hunk file="src/web/app/common/RefractorView.re" baseBlob="0b565e918cd5333c6e29092885dec9a57458b395" -->

```diff
@@ -54,7 +54,8 @@ let mk_data =
       (),
     )
     : list(ProjectorView.Model.projector_data) => {
-  let {measured, term_data, selection_ids, _}: CachedSyntax.t = syntax;
+  let {term_data, selection_ids, _}: CachedSyntax.t = syntax;
+  let measured = CachedSyntax.measured(syntax);
   /* measure + cull BEFORE building per-refractor data: in All mode there are
    * hundreds of refractors but few on screen, so building all then discarding dominated cost */
   Id.Map.bindings(refractors)
```

</details>

<details>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -258,7 +286,7 @@ module Selection = {
   /* Focus a probe on the current line (for end-of-line bounce) */
   let focus_probe_on_row = (model: Model.t): option(Update.t) => {
     let z = model.editor.state.zipper;
-    let measured = model.editor.syntax.measured;
+    let measured = CachedSyntax.measured(model.editor.syntax);
     let caret_row = Zipper.Caret.point(measured, z).row;
     let refractors =
       z.refractors.manuals @ Id.Map.to_list(z.refractors.multis.ephemerals);
```

</details>

<details>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -448,7 +476,7 @@ module View = {
       );
     [
       CaretDec.view(
-        ~measured=syntax.measured,
+        ~measured=CachedSyntax.measured(syntax),
         ~font_metrics=globals.font_metrics,
         z,
       ),
```

</details>

<details>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -467,7 +495,7 @@ module View = {
           ? Highlight.selection_expanded(~term_data=syntax.term_data)
           : Highlight.selection
       )(
-        ~measured=syntax.measured,
+        ~measured=CachedSyntax.measured(syntax),
         ~shape_map=syntax.shape_map,
         ~font_metrics=globals.font_metrics,
         z,
```

</details>

<details>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -478,7 +506,7 @@ module View = {
         globals.color_highlights,
       ),
       VarHighlight.view(
-        ~measured=syntax.measured,
+        ~measured=CachedSyntax.measured(syntax),
         ~font_metrics=globals.font_metrics,
         ~info_map,
         z,
```

</details>

<details>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -498,10 +526,10 @@ module View = {
                    d.typed_len == None
                      ? Some(CompletionQuery.padding(z, d)) : None
                  ),
-            ~measured=syntax.measured,
+            ~measured=CachedSyntax.measured(syntax),
             ~font_metrics=globals.font_metrics,
             ~caret_pos={
-              let p = Zipper.Caret.point(syntax.measured, z);
+              let p = Zipper.Caret.point(CachedSyntax.measured(syntax), z);
               Some((p.row, p.col));
             },
             ~caret_form=
```

</details>

<details>
<summary><code>src/web/app/editors/code/CodeEditable.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeEditable.re" baseBlob="ecad3aa3aff12fad85a91be0797cb5126fae4be7" -->

```diff
@@ -824,7 +987,7 @@ module View = {
       switch (z.selection.content) {
       | [] => false
       | [first, ..._] as content =>
-        let measured = model.editor.syntax.measured;
+        let measured = CachedSyntax.measured(model.editor.syntax);
         switch (
           try(
             Some((
```

</details>

<details>
<summary><code>src/web/app/editors/code/CodeWithStatics.re</code> · CodeWithStatics reads the layout through the accessors.</summary>

<!-- changetour:hunk file="src/web/app/editors/code/CodeWithStatics.re" summary="CodeWithStatics reads the layout through the accessors." baseBlob="c4fa3a938243a3b20b5c5741b6389f2069c37b70" -->

```diff
@@ -270,20 +270,14 @@ module View = {
       editor:
         {
           syntax:
-            {
-              measured,
-              selection_ids,
-              segment,
-              shape_map,
-              refractor_rows,
-              term_data,
-              _,
-            },
+            {selection_ids, shape_map, refractor_rows, term_data, _} as syntax,
           state: {zipper: z, _},
           _,
         },
       _,
     }: Model.t = model;
+    let measured = CachedSyntax.measured(syntax);
+    let segment = CachedSyntax.segment(syntax);
     let info_map = model.statics.info_map;
     let refine_sort = (id, mold_out) =>
       Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out);
```

</details>

<details>
<summary><code>src/web/app/editors/code/ContextMenu.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/code/ContextMenu.re" baseBlob="7be34594f48e28aeba4362c99c308ccd8681c8e7" -->

```diff
@@ -579,7 +579,7 @@ let view =
       z: Haz3lcore.Zipper.t,
     )
     : Node.t => {
-  let caret_point = Zipper.Caret.point(syntax.measured, z);
+  let caret_point = Zipper.Caret.point(CachedSyntax.measured(syntax), z);
   let items = get_all_items(~info_map, ~elaborated, z);
   let menu_items =
     Menu.render(
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -381,7 +421,7 @@ let term =
     ~refine_sort,
     ~term_data=syntax.term_data,
     ~terms=syntax.terms,
-    ~measured=syntax.measured,
+    ~measured=CachedSyntax.measured(syntax),
     ~font_metrics,
     ~clip_right,
   );
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -434,7 +474,12 @@ let completion_clip =
         switch (List.find(~f=has_shard, result.insertions)) {
         | None => None
         | Some(ins) =>
-          switch (CanonicalCompletion.anchor_point(syntax.measured, ins)) {
+          switch (
+            CanonicalCompletion.anchor_point(
+              CachedSyntax.measured(syntax),
+              ins,
+            )
+          ) {
           | None => None
           | Some(p) =>
             /* the viz anchor walks left past same-tile pieces, so it
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -444,7 +489,7 @@ let completion_clip =
               Measured.find_shards(
                 ~msg="Arms.completion_clip",
                 t,
-                syntax.measured,
+                CachedSyntax.measured(syntax),
               )
               |> List.map(~f=((_, sm): Shards.shard) => sm.last)
               |> List.fold_left(
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -467,7 +512,11 @@ let term_range = (~syntax: CachedSyntax.t, p: Piece.t) => {
   | Projector(_)
   | Tile(_) =>
     let id = Language.Any.rep_id(Id.Map.find(Piece.id(p), syntax.terms));
-    TermData.extreme_measures(id, syntax.term_data, syntax.measured);
+    TermData.extreme_measures(
+      id,
+      syntax.term_data,
+      CachedSyntax.measured(syntax),
+    );
   };
 };
 
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -511,7 +560,9 @@ module Errors = {
       switch (Id.Map.find_opt(id, syntax.projectors)) {
       | Some(p) =>
         /* Special case for projectors as they are not in tile map */
-        switch (Id.Map.find_opt(id, syntax.measured.projectors)) {
+        switch (
+          Id.Map.find_opt(id, CachedSyntax.measured(syntax).projectors)
+        ) {
         | Some(measurement) => [
             ShardDec.simple(
               {
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -539,7 +590,7 @@ module Errors = {
             switch (TermData.segment(id, syntax.term_data)) {
             | Some(seg) =>
               Highlight.of_segment(
-                ~measured=syntax.measured,
+                ~measured=CachedSyntax.measured(syntax),
                 ~shape_map=syntax.shape_map,
                 ~font_metrics,
                 ~shape_init=Some(Convex),
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -553,7 +604,7 @@ module Errors = {
             | Some(range) =>
               simple_arm(
                 ~font_metrics,
-                ~rows=syntax.measured.rows,
+                ~rows=CachedSyntax.measured(syntax).rows,
                 ~path_cls=[
                   "child-line",
                   "simple",
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -613,7 +664,7 @@ module Indicated = {
     | Grout(_)
     | Secondary(_) => []
     | Projector(p) =>
-      switch (Measured.find_pr_opt(p, syntax.measured)) {
+      switch (Measured.find_pr_opt(p, CachedSyntax.measured(syntax))) {
       | Some(measurement) => [
           ShardDec.simple(
             {
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -681,7 +732,7 @@ module Indicated = {
         let sort = refine_sort(rep_id, Piece.sort(root) |> fst);
         simple_arm(
           ~font_metrics,
-          ~rows=syntax.measured.rows,
+          ~rows=CachedSyntax.measured(syntax).rows,
           ~path_cls=["child-line", Sort.class_of(sort)],
           range,
         );
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -750,7 +801,7 @@ module Refractors = {
         let kind_cls = ProjectorCore.Kind.name(kind);
         simple_arm(
           ~font_metrics,
-          ~rows=syntax.measured.rows,
+          ~rows=CachedSyntax.measured(syntax).rows,
           ~path_cls=[
             "child-line",
             cls ++ " " ++ kind_cls,
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Arms.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Arms.re" baseBlob="984a28cfe00bd8aa75a32768986466edf7500ffa" -->

```diff
@@ -802,7 +853,7 @@ module Refractors = {
              Haz3lcore.Indicated.index(z) == Some(id)
                ? [
                  Highlight.indicated_refractor(
-                   ~measured=syntax.measured,
+                   ~measured=CachedSyntax.measured(syntax),
                    ~shape_map=syntax.shape_map,
                    ~font_metrics,
                    ~kind=entry.kind,
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Highlight.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Highlight.re" baseBlob="eeb31afac2fb0560aaca3493934092971a0e531b" -->

```diff
@@ -707,7 +707,7 @@ let color =
   switch (TermData.segment(id, syntax.term_data)) {
   | Some(segment) =>
     of_segment(
-      ~measured=syntax.measured,
+      ~measured=CachedSyntax.measured(syntax),
       ~shape_map=syntax.shape_map,
       ~font_metrics,
       ~shape_init=Some(Convex),
```

</details>

<details>
<summary><code>src/web/app/editors/decoration/Highlight.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/decoration/Highlight.re" baseBlob="eeb31afac2fb0560aaca3493934092971a0e531b" -->

```diff
@@ -756,7 +756,11 @@ let incr_eval =
     |> List.dedup_and_sort(~compare=Id.compare)
     |> List.filter_map(~f=id =>
          switch (
-           TermData.extreme_measures(id, syntax.term_data, syntax.measured)
+           TermData.extreme_measures(
+             id,
+             syntax.term_data,
+             CachedSyntax.measured(syntax),
+           )
          ) {
          | Some(range) => Some((id, range))
          | None => None
```

</details>

<details>
<summary><code>src/web/app/editors/lines/LineNumbers.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/lines/LineNumbers.re" baseBlob="c5ab8d455b1c6e80a0ab7f3674a98f2246fb3f18" -->

```diff
@@ -10,7 +10,8 @@ module Model = CodeWithStatics.Model;
 
 module View = {
   let view = (model: Model.t, show_relative_numbers: bool, selected: bool) => {
-    let {editor: {syntax: {measured, _}, state: {zipper, _}, _}, _}: Model.t = model;
+    let {editor: {syntax, state: {zipper, _}, _}, _}: Model.t = model;
+    let measured = CachedSyntax.measured(syntax);
     let num_rows = List.length(measured.piece_rows);
     let empty_row = row => {
       let result = List.nth(List.rev(measured.piece_rows), row);
```

</details>

<details>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -718,7 +1033,7 @@ module View = {
         | Some(result) => [
             test_result_layer(
               ~font_metrics=globals.font_metrics,
-              ~measured=editor.syntax.measured,
+              ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
               result,
             ),
           ]
```

</details>

<details>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -741,7 +1056,7 @@ module View = {
             | Some(result) => [
                 test_result_layer(
                   ~font_metrics=globals.font_metrics,
-                  ~measured=editor.syntax.measured,
+                  ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
                   result,
                 ),
               ]
```

</details>

<details>
<summary><code>src/web/app/editors/result/EvalResult.re</code></summary>

<!-- changetour:hunk file="src/web/app/editors/result/EvalResult.re" baseBlob="423701f58ad4600e5d4643c80f9957cc764c1c38" -->

```diff
@@ -758,7 +1073,7 @@ module View = {
         | Some(result) => [
             test_result_layer(
               ~font_metrics=globals.font_metrics,
-              ~measured=editor.syntax.measured,
+              ~measured=Haz3lcore.CachedSyntax.measured(editor.syntax),
               result,
             ),
           ]
```

</details>

<details>
<summary><code>src/web/app/explainthis/ExplainThis.re</code></summary>

<!-- changetour:hunk file="src/web/app/explainthis/ExplainThis.re" baseBlob="bbac91b6ec380684fbf20896ec2f6f18d588b2ff" -->

```diff
@@ -344,7 +344,7 @@ let expander_deco =
         TermData.extreme_measures(
           id,
           editor.syntax.term_data,
-          editor.syntax.measured,
+          Haz3lcore.CachedSyntax.measured(editor.syntax),
         )
       ) {
       | Some((origin, _)) => origin
```

</details>

<details>
<summary><code>src/web/app/probesystem/ProbeSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/probesystem/ProbeSidebar.re" baseBlob="674d476a18c68537e2d23cd63111f7be2e2267ae" -->

```diff
@@ -506,7 +506,7 @@ let mode_title = (~explain_this_inject) => {
 };
 
 let run_button = (~explain_this_inject, ~editor: CodeEditable.Model.t) => {
-  let measured = editor.editor.syntax.measured;
+  let measured = Haz3lcore.CachedSyntax.measured(editor.editor.syntax);
   div(
     ~attrs=[
       clss(["run-button"]),
```

</details>

<details>
<summary><code>src/web/app/probesystem/ProbeSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/probesystem/ProbeSidebar.re" baseBlob="674d476a18c68537e2d23cd63111f7be2e2267ae" -->

```diff
@@ -541,7 +541,7 @@ let render_print_entry = (entry: print_entry): Node.t =>
   );
 
 let printarium_body = (~explain_this_inject, ~editor: CodeEditable.Model.t) => {
-  let measured = editor.editor.syntax.measured;
+  let measured = Haz3lcore.CachedSyntax.measured(editor.editor.syntax);
   /* Determine what entries to display */
   let entries =
     switch (eval_mode_ref^) {
```

</details>

<details>
<summary><code>src/web/app/sidebar/DebugSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/sidebar/DebugSidebar.re" baseBlob="e032bfc7b190c52ee8677f518797fd912269a506" -->

```diff
@@ -680,7 +680,10 @@ let editor_fields = (editor: Haz3lcore.Editor.t): list(Node.t) => {
   [
     field_str("root sort", sort_str(editor.root)),
     field_str("syntax stale", string_of_bool(syntax.old)),
-    field_str("segment pieces", string_of_int(List.length(syntax.segment))),
+    field_str(
+      "segment pieces",
+      string_of_int(List.length(Haz3lcore.CachedSyntax.segment(syntax))),
+    ),
     field_str(
       "projectors",
       string_of_int(List.length(syntax.projector_list)),
```

</details>

<details>
<summary><code>src/web/app/sidebar/DebugSidebar.re</code></summary>

<!-- changetour:hunk file="src/web/app/sidebar/DebugSidebar.re" baseBlob="e032bfc7b190c52ee8677f518797fd912269a506" -->

```diff
@@ -712,7 +715,10 @@ let syntax_view = (~globals, ~cursor: Cursor.cursor(_)): list(Node.t) => {
         | None => []
         | Some(p) =>
           section(~globals, "Measured", () =>
-            measured_fields(p, editor.syntax.measured)
+            measured_fields(
+              p,
+              Haz3lcore.CachedSyntax.measured(editor.syntax),
+            )
           )
         };
       let editor_sec =
```

</details>

<details>
<summary><code>test/Test_CompletionScoreboard.re</code></summary>

<!-- changetour:hunk file="test/Test_CompletionScoreboard.re" baseBlob="ef2e89e424657fb105a5e1ecd5aa8d16cf6210d9" -->

```diff
@@ -73,7 +73,7 @@ let rec tokens = (seg: Segment.t): list(string) =>
 /* Delimiter-shard targets: every shard of every multi-token tile,
    with the caret point just after its last char */
 let targets = (z: Zipper.t): list((Token.t, Point.t)) => {
-  let measured = CachedSyntax.init(z).measured;
+  let measured = CachedSyntax.init(z) |> CachedSyntax.measured;
   let acc = ref([]);
   let rec walk = (sg: Segment.t) =>
     List.iter(
```

</details>

<details>
<summary><code>test/Test_CompletionScoreboard.re</code></summary>

<!-- changetour:hunk file="test/Test_CompletionScoreboard.re" baseBlob="ef2e89e424657fb105a5e1ecd5aa8d16cf6210d9" -->

```diff
@@ -266,7 +266,7 @@ let run_class = (~prefix_only: bool, name: string, text: string): outcome => {
    result is delimiter-complete. */
 
 let closer_targets = (z: Zipper.t): list((Token.t, Point.t)) => {
-  let measured = CachedSyntax.init(z).measured;
+  let measured = CachedSyntax.init(z) |> CachedSyntax.measured;
   let acc = ref([]);
   let rec walk = (sg: Segment.t) =>
     List.iter(
```

</details>

<details>
<summary><code>test/Test_ExpToSegment.re</code></summary>

<!-- changetour:hunk file="test/Test_ExpToSegment.re" baseBlob="47fdf4325167ac7b0b79510c57a1e0b664889c84" -->

```diff
@@ -1229,8 +1229,10 @@ let roundtrip_defensive_paren_tests = (
 
 /* Defensive printing must be idempotent: parse → print → parse → print
    reaches a fixed point after the first print. Otherwise every editor
-   round-trip adds a layer of parens, e.g. on an ascription that is
-   already parenthesized (`forall x:(([Int]))`). */
+   round-trip (e.g. EditorTransform patches on proof edits) adds a layer
+   of parens, e.g. on an ascription that is already parenthesized
+   (`forall x:(([Int]))` after two induction-case edits). Settings mirror
+   EditorTransform.Splice.to_segment. */
 let editable_print = (exp: Exp.t): string =>
   print_seg(
     ExpToSegment.exp_to_segment(
```

</details>

<details>
<summary><code>test/Test_MultiProbe.re</code></summary>

<!-- changetour:hunk file="test/Test_MultiProbe.re" baseBlob="bf7f2b665f15e9272950fb42c16cabe9887cccd4" -->

```diff
@@ -125,7 +125,7 @@ let test_probe_placement = (~name: string, ~code: string): test_case(_) => {
                   target_id,
                   syntax.term_data,
                   syntax.terms,
-                  syntax.measured,
+                  Haz3lcore.CachedSyntax.measured(syntax),
                   info_map,
                 )
               ) {
```

</details>

<details>
<summary><code>test/Test_TermData.re</code></summary>

<!-- changetour:hunk file="test/Test_TermData.re" baseBlob="a1470805e3830a12acc8de20854c0862240177b7" -->

```diff
@@ -13,7 +13,8 @@ let syntax_from_string = (s: string): Haz3lcore.CachedSyntax.t =>
 
 let root_piece_finds_grout = () => {
   let syntax = syntax_from_string("1 +");
-  let holes = Haz3lcore.Segment.holes(syntax.segment);
+  let holes =
+    Haz3lcore.Segment.holes(Haz3lcore.CachedSyntax.segment(syntax));
   check(bool, "parse produced at least one hole/grout", true, holes != []);
   List.iter(
     ~f=
```

</details>

<details>
<summary><code>test/Test_TermData.re</code></summary>

<!-- changetour:hunk file="test/Test_TermData.re" baseBlob="a1470805e3830a12acc8de20854c0862240177b7" -->

```diff
@@ -45,7 +46,7 @@ let root_piece_finds_tile = () => {
           | Tile(t) => Some(t.id)
           | _ => None
           },
-      syntax.segment,
+      Haz3lcore.CachedSyntax.segment(syntax),
     );
   check(bool, "found tiles", true, tile_ids != []);
   List.iter(
```

</details>

<details>
<summary><code>test/evaluator/Test_Definedness.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Definedness.re" baseBlob="7db981587244d63243467fb8264ad9ce015f18b0" -->

```diff
@@ -40,8 +40,10 @@ let test_open_division_instantiation_pending = () => {
   };
 };
 
-/* A parenthesized inner binder. Binder peeling must look through the
- * parens, or the inner binder is never peeled. */
+/* A parenthesized inner binder. `EditorTransform` wraps a spliced
+ * sub-term in `Parens` whenever it shares a segment level with
+ * siblings. Binder peeling must look through the parens, or the inner
+ * binder is never peeled. */
 let test_parenthesized_binder_still_peels = () => {
   let src = {|theorem t = forall y -> (forall z -> y + z == y + z) proof from y + z == y + z do rewrite refl end end in t|};
   let (pm, proof, _) = obligations(src);
```

</details>

<details>
<summary><code>test/evaluator/Test_Evaluator.re</code></summary>

<!-- changetour:hunk file="test/evaluator/Test_Evaluator.re" baseBlob="ee12beed761e4e262b9b435e2758dac418139056" -->

```diff
@@ -25,6 +25,8 @@ let tests =
     Test_Evaluator_BuiltinsTupleOperations.tests,
     Test_Evaluator_TypAp.tests,
     Test_Stepper.tests,
+    Test_StepperView.tests,
+    Test_StepSearch.tests,
     Test_Evaluator_Properties.tests,
     Test_Evaluator_Performance.tests,
     Test_Evaluator_Modules.tests,
```

</details>

<details>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="51aff106acb0c92c6fdb15a21c0de464d8baaf2f" -->

```diff
@@ -58,6 +58,7 @@ let (suite, exit_with_test_status) =
     @ Test_Evaluator.tests
     @ Test_Editing.tests
     @ Test_TypToSegment.tests
+    @ [Test_EditorTransform.tests]
     @ Test_Reassociate.tests
     @ Test_MultiProbe.tests
     @ [Test_SampleSelection.tests]
```

</details>

<details>
<summary><code>test/haz3ltest.re</code></summary>

<!-- changetour:hunk file="test/haz3ltest.re" baseBlob="51aff106acb0c92c6fdb15a21c0de464d8baaf2f" -->

```diff
@@ -124,8 +125,11 @@ let (suite, exit_with_test_status) =
     @ Test_ShortcutAction.tests
     @ Test_Color.tests
     @ [Test_ExplainThis.tests]
+    @ [Test_SubEditor.tests]
+    @ [Test_ListCaseStep.tests]
     @ [Test_ProofContext.tests]
     @ [Test_ContextInspector.tests]
+    @ [Test_NegativeSelector.tests]
     @ [Test_DefinitionNames.tests]
     @ [Test_ProverKnownBugs.tests]
     @ [Test_TheoremNamespace.tests],
```

</details>

## Lookups that don't raise

The stepper's decorations ask for the extent of many terms on every render, some of which aren't laid out. `Measured.find_p` raises for those, and raising and catching is slow in the browser, so `find_p_opt` returns an option and `TermData` uses it.

<details open>
<summary><code>src/haz3lcore/derived/Measured.re</code> · `find_p_opt`: `find_p` without the exception.</summary>

<!-- changetour:hunk file="src/haz3lcore/derived/Measured.re" summary="`find_p_opt`: `find_p` without the exception." baseBlob="cd167c327b4fdfb0641f004016b5af3ea355b179" -->

```diff
@@ -180,6 +180,32 @@ let find_p = (~msg="", p: Piece.t, map): measurement =>
   | _ => failwith("find_p: " ++ msg ++ "id: " ++ Id.to_string(p |> Piece.id))
   };
 
+/* find_p, for a piece that may not be laid out in `map`. Raising and
+ * catching is slow in the browser, and callers like the stepper's
+ * decorations ask for many such pieces on every render. */
+let find_p_opt = (p: Piece.t, map): option(measurement) =>
+  switch (p) {
+  | Secondary(w) => Id.Map.find_opt(w.id, map.secondary)
+  | Grout(g) => Id.Map.find_opt(g.id, map.grout)
+  | Projector(p) => Id.Map.find_opt(p.id, map.projectors)
+  | Tile(t) =>
+    switch (Id.Map.find_opt(t.id, map.tiles)) {
+    | Some(shards) =>
+      switch (
+        List.Assoc.find(shards, Tile.l_shard(t), ~equal=Int.equal),
+        List.Assoc.find(shards, Tile.r_shard(t), ~equal=Int.equal),
+      ) {
+      | (Some(first), Some(last)) =>
+        Some({
+          origin: first.origin,
+          last: last.last,
+        })
+      | _ => None
+      }
+    | None => None
+    }
+  };
+
 let find_by_id = (id: Id.t, map: t): option(measurement) => {
   switch (Id.Map.find_opt(id, map.secondary)) {
   | Some(m) => Some(m)
```

</details>

<details open>
<summary><code>src/haz3lcore/derived/TermData.re</code> · `extremes_opt` with `List.nth` instead of a caught `nth_exn`.</summary>

<!-- changetour:hunk file="src/haz3lcore/derived/TermData.re" summary="`extremes_opt` with `List.nth` instead of a caught `nth_exn`." baseBlob="324ca3636b46903cbd0d80d563ceffe1ce8ac382" -->

```diff
@@ -46,9 +46,9 @@ let extremes_opt = (id: Id.t, data: t) =>
   switch (Id.Map.find_opt(id, data)) {
   | Some({skel, base_seg, _}) =>
     let (l, r) = Skel.range(skel);
-    switch (List.nth_exn(base_seg, l), List.nth_exn(base_seg, r)) {
-    | exception _ => None
-    | (l, r) => Some((l, r))
+    switch (List.nth(base_seg, l), List.nth(base_seg, r)) {
+    | (Some(l), Some(r)) => Some((l, r))
+    | _ => None
     };
   | None => None
   };
```

</details>

<details open>
<summary><code>src/haz3lcore/derived/TermData.re</code> · The term's range from `find_p_opt`.</summary>

<!-- changetour:hunk file="src/haz3lcore/derived/TermData.re" summary="The term's range from `find_p_opt`." baseBlob="324ca3636b46903cbd0d80d563ceffe1ce8ac382" -->

```diff
@@ -69,11 +69,11 @@ let extreme_measures = (id: Id.t, data: t, measured: Measured.t) =>
   switch (extremes_opt(id, data)) {
   | Some((l, r)) =>
     switch (
-      Measured.find_p(l, measured).origin,
-      Measured.find_p(r, measured).last,
+      Measured.find_p_opt(l, measured),
+      Measured.find_p_opt(r, measured),
     ) {
-    | exception _ => None
-    | (l, r) => Some((l, r))
+    | (Some(l), Some(r)) => Some((l.origin, r.last))
+    | _ => None
     }
   | None => None
   };
```

</details>

In CanonicalCompletion's `derive_insertions`, three `Hashtbl` calls are spelled `Stdlib.Hashtbl`, matching the `Stdlib.Hashtbl.create` that already starts the function. No change in behaviour.

<details open>
<summary><code>src/haz3lcore/derived/CanonicalCompletion.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/derived/CanonicalCompletion.re" baseBlob="50abf78d27a8f7da7bfd824f57bbd8971edd585b" -->

```diff
@@ -2479,7 +2479,7 @@ let derive_insertions =
     List.iter(
       ~f=
         (p: Piece.t) => {
-          Hashtbl.replace(orig_ids, Piece.id(p), ());
+          Stdlib.Hashtbl.replace(orig_ids, Piece.id(p), ());
           switch (p) {
           | Tile(t) => List.iter(~f=collect, t.children)
           | _ => ()
```

</details>

<details open>
<summary><code>src/haz3lcore/derived/CanonicalCompletion.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/derived/CanonicalCompletion.re" baseBlob="50abf78d27a8f7da7bfd824f57bbd8971edd585b" -->

```diff
@@ -2491,7 +2491,7 @@ let derive_insertions =
   let rec_of = (tid: Id.t) =>
     List.find(~f=(r: shard_record) => Id.equal(r.tile_id, tid), records);
   let originals_of = (t: Tile.t): list(int) =>
-    Hashtbl.mem(orig_ids, t.id)
+    Stdlib.Hashtbl.mem(orig_ids, t.id)
       ? switch (rec_of(t.id)) {
         | Some(r) => r.original_shards
         | None => t.shards
```

</details>

<details open>
<summary><code>src/haz3lcore/derived/CanonicalCompletion.re</code></summary>

<!-- changetour:hunk file="src/haz3lcore/derived/CanonicalCompletion.re" baseBlob="50abf78d27a8f7da7bfd824f57bbd8971edd585b" -->

```diff
@@ -2528,7 +2528,7 @@ let derive_insertions =
                 @ weave(rest, chrest);
               };
             weave(t.shards, t.children);
-          | p => [(LPiece(p), Hashtbl.mem(orig_ids, Piece.id(p)))]
+          | p => [(LPiece(p), Stdlib.Hashtbl.mem(orig_ids, Piece.id(p)))]
           },
       sg,
     );
```

</details>

<!-- changetour:excluded-section -->

<!-- changetour:exclude file="test/evaluator/Test_StepperView.re" reason="Added file of 3175 lines; GitHub gives no patch for it." -->
