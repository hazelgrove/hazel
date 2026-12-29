open Util;
open Language;
open Poly;

/* The stepper: a proof drawn as a chain of rows, one per step, each
 * showing the goal the step starts from and the step's justification.
 * Where a chain is unfinished, its last row holds the write box, where the
 * user writes the next step.
 *
 * The rows are a projection of the proof syntax and the checker's
 * ProofMap (StepperRows), walked again on every render. A row changes
 * the proof only by patching its syntax (StepperPicker.Patches); the
 * next check gives the next rows. The only state is each row's own UI
 * state: its goal's editor, which holds the selection, and its write
 * box. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Rows = StepperRows;
module Picker = StepperPicker;

module Model = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type tab =
    | Write
    | Step
    | Strategy;

  /* The write box at the end of an unfinished chain. Its text stays while
   * the row exists, and goes with it. */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type box = {
    /* None until the user picks a tab: then the stepper's default. */
    tab: option(tab),
    editor: CodeEditable.Model.t,
    /* What Tab takes, for the goal and its selection. */
    ghost: option(Picker.Ghost.t),
    /* The search for steps to the typed goal, while the box holds a
     * complete expression. */
    search: option(StepSearch.t),
    /* The rules' uses listed under the box, while it holds text. */
    suggestions: option(StepSearch.Suggestions.t),
    /* The listed item chosen with the arrow keys. */
    chosen: option(int),
    /* Counts the searches started and the slices run, so that each
     * render of a running search asks for its next slice once. */
    generation: int,
    /* Counts the changes to what the box searches for. */
    edits: int,
    /* Whether typing has paused since the last edit. Until it has, a
     * search that found nothing doesn't say so: the text is likely half
     * typed. */
    paused: bool,
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type local = {
    goal: Picker.Goal.t,
    /* For a row where its chain continues. */
    box: option(box),
    /* The side conditions shown open, by index into the row's
     * `StepperRows.side_conditions`. */
    expanded: list(int),
    /* The program is being checked again, so the row offers nothing: its
     * goal is from the last check, or, for a step written since, it is the
     * goal of the row above, shown until the check gives the row its own. */
    checking: bool,
    /* Where the goal editor's highlights and lines go. */
    deco: StepperEditor.Deco.t,
  };

  /* A write from a row's box, kept until the steps written are checked. */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type write = {
    /* The goal of the row written from, which the rows of the steps
     * written show until they are checked. */
    from: Picker.Goal.t,
    /* The box where the proof goes on, and the tab it opens on: the tab
     * written from. That box exists only once the write is reparsed. */
    next: Rows.key,
    tab: option(tab),
  };

  /* Each row's state, by its key (StepperRows.key). */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    incoming: Id.Map.t(local),
    outgoing: Id.Map.t(local),
    last_write: option(write),
  };

  let init = {
    incoming: Id.Map.empty,
    outgoing: Id.Map.empty,
    last_write: None,
  };

  let find = ((id, side): Rows.key, model: t): option(local) =>
    switch (side) {
    | Incoming => Id.Map.find(model.incoming, id)
    | Outgoing => Id.Map.find(model.outgoing, id)
    };

  let add = ((id, side): Rows.key, local: local, model: t): t =>
    switch (side) {
    | Incoming => {
        ...model,
        incoming: Id.Map.set(model.incoming, ~key=id, ~data=local),
      }
    | Outgoing => {
        ...model,
        outgoing: Id.Map.set(model.outgoing, ~key=id, ~data=local),
      }
    };

  /* Whether the box's search or suggestions have work left. */
  let running = (box: box): bool =>
    switch (box.search, box.suggestions) {
    | (Some({status: Searching, _}), _) => true
    | (_, Some(suggestions)) => !StepSearch.Suggestions.is_done(suggestions)
    | (_, None) => false
    };

  /* The box's tabs, its default first. A cell's stepper steps a program,
   * so it has no Strategy tab, and starts on Step. Writing out steps,
   * there is no Step tab, whose marks hand over the next step. */
  let tabs = (~settings: CoreSettings.t, ~cell: bool): list(tab) =>
    switch (settings.evaluation.write_out_steps, cell) {
    | (false, true) => [Step, Write]
    | (false, false) => [Write, Step, Strategy]
    | (true, true) => [Write]
    | (true, false) => [Write, Strategy]
    };

  /* Whether nothing is typed in the box. */
  let is_empty = (box: box): bool =>
    switch (Exp.term_of(CodeEditable.Model.get_statics(box.editor).term)) {
    | EmptyHole => true
    | _ => false
    };
};

/* The goal editors drawn last, by row key. A row whose goal editor's
 * inputs are all the same objects as when it was drawn gets the same node,
 * which the virtual DOM then skips. Kept outside the model, as only the
 * view uses it.
 *
 * A kept node keeps the handlers it was drawn with, so they call those of
 * the latest render instead, which each render sets: a click acts on the
 * proof as it is, not as it was when the node was drawn. */
module Drawn = {
  type inputs = {
    editor: StepperEditor.Model.t,
    focused: bool,
    settings: Settings.t,
    font_metrics: FontMetrics.t,
    meta_down: bool,
    color_highlights: option(ColorSteps.colorMap),
  };

  type handlers = {
    signal: StepperEditor.View.event => Ui_effect.t(unit),
    inject: StepperEditor.Update.t => Ui_effect.t(unit),
    keys: Key.t => option(Ui_effect.t(unit)),
  };

  type entry = {
    inputs,
    node: Virtual_dom.Vdom.Node.t,
    current: ref(handlers),
  };

  let entries: Hashtbl.t(Rows.key, entry) = Hashtbl.create(64);

  /* Goal editors drawn again, and reused. */
  let drawn = ref(0);
  let reused = ref(0);

  let same = (a: inputs, b: inputs) =>
    phys_equal(a.editor.editor, b.editor.editor)
    && phys_equal(a.editor.deco, b.editor.deco)
    && a.editor.hints == b.editor.hints
    && a.editor.replacing == b.editor.replacing
    && a.editor.previewing == b.editor.previewing
    && a.focused == b.focused
    && phys_equal(a.settings, b.settings)
    && phys_equal(a.font_metrics, b.font_metrics)
    && a.meta_down == b.meta_down
    && phys_equal(a.color_highlights, b.color_highlights);

  let view =
      (
        key: Rows.key,
        inputs: inputs,
        handlers: handlers,
        draw: handlers => Virtual_dom.Vdom.Node.t,
      )
      : Virtual_dom.Vdom.Node.t =>
    switch (Hashtbl.find_opt(entries, key)) {
    | Some(entry) when same(entry.inputs, inputs) =>
      entry.current := handlers;
      incr(reused);
      entry.node;
    | Some(_)
    | None =>
      let current = ref(handlers);
      let node =
        draw({
          signal: e => current^.signal(e),
          inject: a => current^.inject(a),
          keys: k => current^.keys(k),
        });
      Hashtbl.replace(
        entries,
        key,
        {
          inputs,
          node,
          current,
        },
      );
      incr(drawn);
      node;
    };

  /* Forgets the rows of `before` that `after` doesn't have. */
  let prune = (~before: Model.t, ~after: Model.t) => {
    let forget = (side: Rows.side, kept, ~key as id, ~data as _) =>
      if (!Id.Map.mem(kept, id)) {
        Hashtbl.remove(entries, (id, side));
      };
    Id.Map.iteri(before.incoming, ~f=forget(Incoming, after.incoming));
    Id.Map.iteri(before.outgoing, ~f=forget(Outgoing, after.outgoing));
  };
};

/* A row's actions. The stepper's other kind of action, a patch to the
 * proof, goes to whoever owns the proof text (`~edit_syntax`). */
module Update = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action =
    | Goal(CodeSelectable.Update.t)
    | Tab(Model.tab)
    | BoxEditor(CodeEditable.Update.t)
    /* Runs a slice of the box's search, if it is still the search of
     * that generation. */
    | SearchSlice(int)
    /* Typing has paused since the edit counted, unless another came
     * after it. */
    | Paused(int)
    /* An item listed under the box, by index, or none. */
    | Choose(option(int))
    /* Replaces the box's text with a name it completes to. */
    | Complete(string)
    | ToggleCondition(int)
    /* Makes a relation the prefix of the steps the box writes and offers,
     * or none. */
    | Prefix(option(Relation.t))
    /* A step was written at the row, and the proof goes on at the box
     * with this key, which keeps the row's tab. */
    | Wrote(Rows.key);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = (Rows.key, action);

  /* The box's text is an expression in the goal's scope. */
  /* Writing out steps, the box's editor completes nothing either. */
  let box_settings = (goal: Picker.Goal.t, settings: CoreSettings.t) =>
    goal.settings.evaluation.write_out_steps
      ? {
        ...settings,
        assist: false,
      }
      : settings;

  let calculate_box = (~settings, goal: Picker.Goal.t, editor) =>
    CodeEditable.Update.calculate(
      ~settings=box_settings(goal, settings),
      ~is_edited=true,
      ~is_dynamic_term=true,
      ~dynamics=Dynamics.Map.empty,
      ~stitch=x => x,
      ~ctx=Picker.Goal.writing_ctx(goal),
      editor,
    );

  let ghost = (goal: Picker.Goal.t) =>
    goal.settings.evaluation.write_out_steps
      ? None : Picker.Ghost.mk(goal, ~selected=Picker.Goal.selected(goal));

  /* The goal typed into the box, or None while it is empty or
   * incomplete. */
  let wanted = (editor: CodeEditable.Model.t): option(Exp.t) => {
    let statics = CodeEditable.Model.get_statics(editor);
    let rec complete = (e: Exp.t) =>
      switch (Exp.term_of(e)) {
      | EmptyHole
      | MultiHole(_)
      | Invalid(_) => false
      | _ => List.for_all(~f=complete, Occurrence.children(e))
      };
    statics.error_ids == [] && complete(statics.term)
      ? Some(statics.elaborated) : None;
  };

  /* The box's text, if it is a single name. */
  let typed_name = (editor: CodeEditable.Model.t): option(string) =>
    switch (Exp.term_of(CodeEditable.Model.get_statics(editor).term)) {
    | Var(x) => Some(x)
    | _ => None
    };

  /* The part of the goal selected, when it is less than all of it. */
  let selected_part = (goal: Picker.Goal.t): option(Occurrence.t) =>
    switch (Picker.Goal.selected(goal)) {
    | Some(Node(node))
        when Id.equal(Exp.rep_id(node), Exp.rep_id(goal.written)) =>
      None
    | Some(part) => Some(part)
    | None => None
    };

  /* How a step's resulting goal is shown in the box: with part of the
   * goal selected, as what that part becomes, as the box's text is that
   * part's replacement. The step changes only the node it acts on
   * (`acts_on`, the whole goal when None), so the goal around that node is
   * as it was in the result: the outer of the selected part and that node
   * is at the same place in both, and what is there in the result is what
   * the step made of it. */
  let shown_result =
      (goal: Picker.Goal.t, ~acts_on: option(Exp.t), result: Exp.t): Exp.t => {
    let rec path = (id, e: Exp.t): option(list(int)) =>
      Id.equal(Exp.rep_id(e), id)
        ? Some([])
        : List.find_mapi(Occurrence.children(e), ~f=(i, c) =>
            path(id, c) |> Option.map(~f=p => [i, ...p])
          );
    let rec follow = (path, e: Exp.t): option(Exp.t) =>
      switch (path) {
      | [] => Some(e)
      | [i, ...rest] =>
        List.nth(Occurrence.children(e), i) |> Option.bind(~f=follow(rest))
      };
    let rec is_prefix = (a, b) =>
      switch (a, b) {
      | ([], _) => true
      | ([x, ...a], [y, ...b]) => x == y && is_prefix(a, b)
      | ([_, ..._], []) => false
      };
    let path_of = (node: Exp.t) => path(Exp.rep_id(node), goal.written);
    let selected =
      Option.bind(selected_part(goal), ~f=part =>
        path_of(Occurrence.node(part))
      );
    let acted =
      switch (acts_on) {
      | Some(node) => path_of(node)
      | None => Some([])
      };
    switch (selected, acted) {
    | (Some(selected), Some(acted)) =>
      follow(is_prefix(acted, selected) ? acted : selected, result)
      |> Option.value(~default=result)
    | (Some(_), None)
    | (None, _) => result
    };
  };

  /* What the box's ghost shows: what Tab's step makes of the selected
   * part, or of the goal with nothing selected. That is the ghost's own
   * result already (`Picker.Ghost.mk`), unlike a use's, which is the
   * whole goal and so goes through `shown_result`. */
  let shown_ghost = (_goal: Picker.Goal.t, g: Picker.Ghost.t): Exp.t =>
    g.result;

  /* A part as the goal editor marks it. */
  let ends = (part: Occurrence.t): StepperEditor.Deco.part => {
    let (first, last) = Occurrence.ends(part);
    (Exp.rep_id(first), Exp.rep_id(last));
  };

  /* What the box's text asks for against `goal`: a search for it as a
   * goal and the uses of every rule, or, when it names a rule, that
   * rule's uses alone. With part of the goal selected, the text is that
   * part's replacement, and the uses are those inside it. Suggestions
   * already listed for the same rules and part are kept, unless the goal
   * is new. */
  let search =
      (~new_goal=false, goal: Picker.Goal.t, box: Model.box): Model.box => {
    let part = selected_part(goal);
    let start = typed =>
      switch (part) {
      | Some(Node(node)) =>
        Some(
          StepSearch.start(
            goal,
            ~selected=Some((Exp.rep_id(node), typed)),
            ~wanted=Occurrence.replace(Node(node), goal.written, typed),
          ),
        )
      | Some(Run(_) as run) =>
        Picker.Goal.target(goal, run)
        |> Option.map(~f=at =>
             StepSearch.start_within(goal, at, ~wanted=typed)
           )
      | None => Some(StepSearch.start(goal, ~selected=None, ~wanted=typed))
      };
    let same_part = (a, b) =>
      switch (a, b) {
      | (Some(a), Some(b)) => Occurrence.same(a, b)
      | (None, None) => true
      | (Some(_), None)
      | (None, Some(_)) => false
      };
    let rule =
      switch (typed_name(box.editor)) {
      | Some(name)
          when
            List.Assoc.mem(StepSearch.names(goal), name, ~equal=String.equal) =>
        Some(name)
      | Some(_)
      | None => None
      };
    {
      ...box,
      search:
        rule == None ? Option.bind(wanted(box.editor), ~f=start) : None,
      suggestions:
        switch (box.suggestions) {
        | _ when Model.is_empty(box) => None
        /* Each use listed gives its goal, so the list would hand over
         * the next step. */
        | _ when goal.settings.evaluation.write_out_steps => None
        | Some(suggestions)
            when
              suggestions.rule == rule
              && same_part(suggestions.at, part)
              && !new_goal =>
          Some(suggestions)
        | Some(_)
        | None => Some(StepSearch.Suggestions.start(~rule, ~at=part))
        },
      chosen: None,
      generation: box.generation + 1,
      edits: box.edits + 1,
      /* An empty box has nothing to hold back. */
      paused: Model.is_empty(box),
    };
  };

  /* What the box lists, at most eight, and which is highlighted: the
   * one chosen with the arrows, or else the first completion, the first
   * use of a rule named in full, or the use that gives the typed goal. */
  let listing =
      (goal: Picker.Goal.t, box: Model.box)
      : (list(StepSearch.item), option(int)) => {
    let items =
      StepSearch.items(
        goal,
        ~typed_name=typed_name(box.editor),
        box.suggestions,
      )
      |> ListUtil.take(8);
    let gives_typed = (item: StepSearch.item) =>
      switch (item, box.search) {
      | (Use(use), Some(search)) =>
        StepSearch.reaches(
          goal,
          StepSearch.comparable(use.result),
          search.wanted,
        )
      | _ => false
      };
    /* The steps the search found to the typed goal, listed first unless a
     * listed use already gives it: so a goal that also starts a name
     * (`n`) can still be reached, by algebra say, with Enter. */
    let reach =
      switch (box.search) {
      | Some({status: Found([_, ..._] as steps), _})
          when !List.exists(items, ~f=gives_typed) => [
          StepSearch.Reach(steps),
        ]
      | _ => []
      };
    let named =
      switch (reach, items, box.suggestions) {
      | ([_, ..._], _, _)
      | ([], [Complete(_), ..._], _)
      | ([], [_, ..._], Some({rule: Some(_), _})) => Some(0)
      | ([], _, _) =>
        List.findi(items, ~f=(_, item) => gives_typed(item))
        |> Option.map(~f=fst)
      };
    let items = reach @ items |> ListUtil.take(8);
    (
      items,
      switch (box.chosen) {
      | Some(i) when i < List.length(items) => Some(i)
      | Some(_)
      | None => named
      },
    );
  };

  /* How long a slice of the search may run before the browser gets its
   * turn. A slice ends only between candidates, so it can run over by
   * one check. */
  let slice_ms = 15.;

  let new_box = (~settings, ~checking, goal: Picker.Goal.t): Model.box => {
    tab: None,
    editor:
      CodeEditable.Model.mk(
        Haz3lcore.Editor.Model.mk(Haz3lcore.Zipper.init(), ~root=Exp),
      )
      |> calculate_box(~settings, goal),
    ghost: checking ? None : ghost(goal),
    search: None,
    suggestions: None,
    chosen: None,
    generation: 0,
    edits: 0,
    paused: true,
  };

  /* A box under a borrowed goal offers nothing: its offers would act on
   * the wrong goal. */
  let quiet = (box: Model.box): Model.box => {
    ...box,
    ghost: None,
    search: None,
    suggestions: None,
    chosen: None,
  };

  /* The part of the goal that what the box would write next acts on: the
   * highlighted use's part; for the steps the search found, the part of
   * the goal they change. A step at the root acts on the whole goal. A name
   * the text completes to writes no step, so it acts on nothing. With
   * nothing listed nothing is previewed, not even Tab's step, so a box at
   * rest underlines nothing. */
  let previewed = (goal: Picker.Goal.t, box: Model.box): option(Exp.t) =>
    switch (listing(goal, box)) {
    | (items, Some(i)) =>
      switch (List.nth(items, i), box.search) {
      | (Some(Use(use)), _) => Some(use.part)
      | (Some(Reach(_)), Some(search)) =>
        let compared = StepSearch.comparable(goal.written);
        switch (StepSearch.differing(compared, search.wanted)) {
        | Some((part, _)) =>
          /* The part as compared, found in the goal by the ids it keeps
           * (all but those of the ascriptions it drops). */
          Picker.self_and_ancestors(Exp.rep_id(part), compared)
          |> Option.value(~default=[])
          |> List.find_map(~f=e =>
               Exp.find_by_id(Exp.rep_id(e), goal.written)
             )
        | None => None
        };
      | (Some(Complete(_) | Reach(_)), _)
      | (None, _) => None
      }
    | (_, None) => None
    };

  /* The goal editor's decorations, for a row whose step acts on
   * `acts_on`. The row's state itself when they are the same. */
  let decorate = (~acts_on, local: Model.local): Model.local => {
    let goal = local.goal;
    let previewing =
      Option.bind(local.box, ~f=previewed(goal))
      |> Option.bind(~f=Picker.Goal.drawn_id(goal))
      |> Option.map(~f=id => (id, id));
    let offers = !goal.settings.evaluation.write_out_steps;
    let deco =
      StepperEditor.Deco.update(
        ~syntax=goal.editor.editor.syntax,
        {
          next_steps: offers ? Picker.Goal.step_ids(goal) : [],
          refls: offers ? List.map(~f=Exp.rep_id, goal.refls) : [],
          acts_on,
          selected: Option.map(~f=ends, selected_part(goal)),
          previewing,
        },
        local.deco,
      );
    phys_equal(deco, local.deco)
      ? local
      : {
        ...local,
        deco,
      };
  };

  let update =
      (~settings: Settings.t, (key, action): t, model: Model.t)
      : Updated.t(Model.t) =>
    switch (Model.find(key, model)) {
    | None => model |> Updated.raise_invalid_action
    | Some(local) =>
      open Updated;
      let set = (local: Model.local) =>
        Model.add(
          key,
          decorate(
            ~acts_on=local.deco.marks.acts_on,
            local.checking
              ? {
                ...local,
                box: Option.map(~f=quiet, local.box),
              }
              : local,
          ),
          model,
        );
      let set_box = (box: Model.box) =>
        set({
          ...local,
          box: Some(box),
        });
      switch (action, local.box) {
      /* A changed selection changes what Tab takes, and what the box's
       * text replaces. */
      | (Goal(a), _) =>
        let* editor =
          CodeSelectable.Update.update(~settings, a, local.goal.editor);
        let goal = {
          ...local.goal,
          editor,
        };
        let part = goal => Option.map(~f=ends, selected_part(goal));
        set({
          ...local,
          goal,
          box:
            Option.map(
              ~f=
                (box: Model.box) => {
                  let box = {
                    ...box,
                    ghost: ghost(goal),
                  };
                  part(goal) == part(local.goal) ? box : search(goal, box);
                },
              local.box,
            ),
        });
      /* Step and Proof strategy act on the whole goal, so they drop a
       * selection made to write a part's replacement. */
      | (Tab(tab), Some(box)) =>
        let (goal, box) =
          switch (tab, selected_part(local.goal)) {
          | (Step | Strategy, Some(_)) =>
            let unselected =
              CodeSelectable.Update.update(
                ~settings,
                Unselect(None),
                local.goal.editor,
              );
            let goal = {
              ...local.goal,
              editor: unselected.model,
            };
            (
              goal,
              search(
                goal,
                {
                  ...box,
                  ghost: ghost(goal),
                },
              ),
            );
          | (Write | Step | Strategy, _) => (local.goal, box)
          };
        set({
          ...local,
          goal,
          box:
            Some({
              ...box,
              tab: Some(tab),
            }),
        })
        |> return_quiet(~logged=true);
      /* A changed text is searched for afresh. The box's text isn't part of
       * the program, so typing in it isn't an edit of the cell, which would
       * check the whole program again. */
      | (BoxEditor(a), Some(box)) =>
        let* editor = {
          ...
            CodeEditable.Update.update(
              ~settings={
                ...settings,
                core: box_settings(local.goal, settings.core),
              },
              a,
              box.editor,
            ),
          is_edit: false,
        };
        let editor =
          calculate_box(~settings=settings.core, local.goal, editor);
        let changed =
          !
            Exp.fast_equal_with_annotations(
              CodeEditable.Model.get_statics(box.editor).term,
              CodeEditable.Model.get_statics(editor).term,
            );
        let box = {
          ...box,
          editor,
        };
        /* An empty box showing a ghost keeps its caret before the hole,
         * where the ghost starts. */
        let box =
          Model.is_empty(box) && box.ghost != None
            ? {
              ...box,
              editor:
                CodeEditable.Update.update(
                  ~settings,
                  Perform(Move(Start)),
                  box.editor,
                ).
                  model,
            }
            : box;
        set_box(changed ? search(local.goal, box) : box);
      /* The search first, then the suggestions. */
      | (SearchSlice(generation), Some(box))
          when generation == box.generation && Model.running(box) =>
        let deadline = JsUtil.precise_timestamp() +. slice_ms;
        let continue_ = () => JsUtil.precise_timestamp() < deadline;
        let ran = {
          ...box,
          search:
            Option.map(
              ~f=
                (search: StepSearch.t) =>
                  search.status == Searching
                    ? StepSearch.run(
                        ~continue_,
                        ~algebra=RewriteChecker.check_rewrite,
                        local.goal,
                        search,
                      )
                    : search,
              box.search,
            ),
          suggestions:
            Option.map(
              ~f=StepSearch.Suggestions.run(~continue_, local.goal),
              box.suggestions,
            ),
        };
        /* While Z3 is loading, an algebra check has no answer, so a slice
         * may have passed over steps it would find with one. Its work is
         * dropped, and the slice runs again. */
        set_box({
          ...Z3Js.Page.loading() ? box : ran,
          generation: generation + 1,
        })
        |> return_quiet;
      | (SearchSlice(_), _) => model |> return_quiet
      | (Paused(edits), Some(box)) when edits == box.edits =>
        set_box({
          ...box,
          paused: true,
        })
        |> return_quiet
      | (Paused(_), _) => model |> return_quiet
      | (Choose(chosen), Some(box)) =>
        set_box({
          ...box,
          chosen,
        })
        |> return_quiet(~logged=true)
      | (Complete(name), Some(box)) =>
        let editor =
          Haz3lcore.Parser.to_zipper(~root=Exp, name)
          |> Option.value(~default=Haz3lcore.Zipper.init())
          |> Haz3lcore.Editor.Model.mk(~root=Exp)
          |> CodeEditable.Model.mk
          |> calculate_box(~settings=settings.core, local.goal);
        set_box(
          search(
            local.goal,
            {
              ...box,
              editor,
            },
          ),
        )
        |> return(~is_edit=false, ~scroll=IfCaretVisible);
      | (Prefix(prefix), Some(box)) =>
        let goal =
          Picker.Goal.rebuild(
            ~settings=local.goal.settings,
            {
              ...local.goal,
              prefix,
            },
          );
        set({
          ...local,
          goal,
          box:
            Some(
              search(
                ~new_goal=true,
                goal,
                {
                  ...box,
                  ghost: ghost(goal),
                },
              ),
            ),
        })
        |> return(~is_edit=false, ~scroll=IfCaretVisible);
      | (ToggleCondition(i), _) =>
        set({
          ...local,
          expanded:
            List.mem(local.expanded, i, ~equal=Int.equal)
              ? List.filter(~f=(!=)(i), local.expanded)
              : [i, ...local.expanded],
        })
        |> return_quiet(~logged=true)
      /* A strategy is an occasional intervention, so the box after it
       * opens on the stepper's default tab. */
      | (Wrote(next), _) =>
        {
          ...model,
          last_write:
            Some({
              from: local.goal,
              next,
              tab:
                switch (local.box) {
                | Some({tab: Some((Write | Step) as tab), _}) => Some(tab)
                | Some({tab: Some(Strategy) | None, _})
                | None => None
                },
            }),
        }
        |> return_quiet
      | (Tab(_) | BoxEditor(_) | Choose(_) | Complete(_) | Prefix(_), None) =>
        model |> raise_invalid_action
      };
    };

  /* While a check runs, the rows of steps written since the last check
   * have no goal. Each borrows the goal and scope of the row above it, or
   * at the start of a chain those of the row written from, so that the
   * chain keeps its rows, and its box, until the check lands. */
  let borrowed =
      (~written_from: option((Exp.t, SemanticCtx.t)), rows: list(Rows.t))
      : list((Rows.key, (Exp.t, SemanticCtx.t))) => {
    let rec chain = (above, rows: list(Rows.t)) =>
      List.fold_left(
        ~f=
          ((acc, above), row: Rows.t) => {
            let (here, acc) =
              switch (row.goal, Rows.ctx(row), row.entry, above) {
              | (Some(goal), Some(ctx), _, _) => (Some((goal, ctx)), acc)
              | (_, _, None, Some(above)) => (
                  Some(above),
                  [(row.key, above), ...acc],
                )
              | (_, _, Some(_), _)
              | (_, _, None, None) => (None, acc)
              };
            let nested =
              switch (row.kind) {
              | Step(Body(rows))
              | Step(Focus(rows)) => chain(None, rows)
              | Step(Cases(cases)) =>
                List.concat_map(~f=((_, rows)) => chain(None, rows), cases)
              | Step(Premises({sub, body})) =>
                chain(None, sub) @ chain(None, body)
              | Step(Leaf)
              | Hole
              | End => []
              };
            let below =
              switch (row.entry) {
              | Some({outgoing: Some(outgoing), ctx, _}) =>
                Some((outgoing, ctx))
              | Some({outgoing: None, _})
              | None => here
              };
            (nested @ acc, below);
          },
        ~init=([], above == None ? written_from : above),
        rows,
      )
      |> fst;
    chain(None, rows);
  };

  /* The state for `rows`, rebuilt from the walk: a row carries over its
   * last state, preparing its goal again only if the goal or the settings
   * changed, and a row the walk doesn't reach is dropped with its state.
   * A row with no goal has nothing to step, so no state, unless
   * `checking` says a check will give it one. While `checking`, every
   * row's offers wait for that check. */
  let calculate =
      (
        ~settings: CoreSettings.t,
        ~program: Picker.Program.t,
        ~checking=false,
        rows: list(Rows.t),
        model: Model.t,
      )
      : Model.t => {
    let borrowed =
      checking
        ? borrowed(
            ~written_from=
              Option.map(
                ~f=(w: Model.write) => (w.from.written, w.from.ctx),
                model.last_write,
              ),
            rows,
          )
        : [];
    List.fold_left(
      ~f=
        (acc, row: Rows.t) => {
          let source =
            switch (
              row.goal,
              Rows.ctx(row),
              List.Assoc.find(borrowed, row.key, ~equal=Poly.equal),
            ) {
            | (Some(written), Some(ctx), _) =>
              Some((written, ctx, checking))
            | (_, _, Some((written, ctx))) => Some((written, ctx, true))
            | (_, _, None) => None
            };
          switch (source) {
          | Some((written, ctx, checking)) =>
            /* A box carries its text over to its row's new goal, and
             * searches again from it. */
            let with_goal = (local: Model.local, goal): Model.local => {
              ...local,
              goal,
              checking,
              box:
                Option.map(
                  ~f=
                    (box: Model.box) => {
                      let editor = calculate_box(~settings, goal, box.editor);
                      checking
                        ? quiet({
                            ...box,
                            editor,
                          })
                        : search(
                            ~new_goal=true,
                            goal,
                            {
                              ...box,
                              editor,
                              ghost: ghost(goal),
                            },
                          );
                    },
                  local.box,
                ),
            };
            let local: Model.local =
              switch (Model.find(row.key, model)) {
              | Some(local)
                  when Picker.Goal.is_for(local.goal, ~program, ~ctx, written) =>
                let goal = {
                  ...local.goal,
                  ctx,
                  asked: Rows.asked(row),
                  program,
                };
                switch (
                  CoreSettings.eq_ignoring_stepper_modals(
                    goal.settings,
                    settings,
                  ),
                  local.checking == checking,
                ) {
                | (true, true) when phys_equal(ctx, local.goal.ctx) => local
                | (true, true) => {
                    ...local,
                    goal,
                  }
                | (true, false) => with_goal(local, goal)
                | (false, _) =>
                  with_goal(local, Picker.Goal.rebuild(~settings, goal))
                };
              | Some(local) =>
                with_goal(
                  local,
                  Picker.Goal.mk(
                    ~settings,
                    ~program,
                    ~ctx,
                    ~asked=Rows.asked(row),
                    written,
                  ),
                )
              | None =>
                /* A borrowed goal is usually the one written from, whose
                 * preparation can be reused. Its selection was made at the
                 * row written from, for that row's box to write. */
                let goal: Picker.Goal.t =
                  switch (model.last_write) {
                  | Some({from, _})
                      when
                        checking
                        && Picker.Goal.is_for(from, ~program, ~ctx, written)
                        && CoreSettings.eq_ignoring_stepper_modals(
                             from.settings,
                             settings,
                           ) => {
                      ...Picker.Goal.unselected(~settings, from),
                      ctx,
                      asked: Rows.asked(row),
                      program,
                    }
                  | Some(_)
                  | None =>
                    Picker.Goal.mk(
                      ~settings,
                      ~program,
                      ~ctx,
                      ~asked=Rows.asked(row),
                      written,
                    )
                  };
                {
                  goal,
                  box: None,
                  expanded: [],
                  checking,
                  deco:
                    StepperEditor.Deco.mk(
                      ~syntax=goal.editor.editor.syntax,
                      StepperEditor.Deco.no_marks,
                    ),
                };
              };
            /* A row keeps its key when the steps after it change whether a
             * step can be written there. */
            let local =
              switch (row.continues, local.box) {
              | (true, None) =>
                let tab =
                  switch (model.last_write) {
                  | Some({next, tab, _}) when next == row.key => tab
                  | Some(_)
                  | None => None
                  };
                let box = {
                  ...new_box(~settings, ~checking, local.goal),
                  tab,
                };
                {
                  ...local,
                  box: Some(checking ? quiet(box) : box),
                };
              | (false, Some(_)) => {
                  ...local,
                  box: None,
                }
              | (true, Some(_))
              | (false, None) => local
              };
            Model.add(
              row.key,
              decorate(~acts_on=Picker.Goal.acts_on(local.goal, row), local),
              acc,
            );
          | None => acc
          };
        },
      ~init={
        ...Model.init,
        last_write: checking ? model.last_write : None,
      },
      Rows.all(rows),
    )
    |> (
      after => {
        Drawn.prune(~before=model, ~after);
        after;
      }
    );
  };
};

module Focus = {
  /* Which sub-editor of a step: a form's argument, the name it gives a
   * fact, a split's scrutinee, or its i-th case's pattern. */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type slot =
    | Arg
    | Name
    | Scrut
    | Pattern(int);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Goal(Rows.key)
    /* A row's write box. */
    | Box(Rows.key)
    /* A sub-editor onto the proof text (SubEditor), by its step's id. Its
     * caret is the backing editor's, so this only says which one has
     * focus. */
    | Splice(Id.t, slot);

  /* The box where the proof goes on once `steps` are written in a chain:
   * the first hole they leave, or the row after the last of them. The
   * steps keep their ids through the write's reparse, so the key is known
   * before that row exists. */
  let after_write = (steps: list(Proof.t)): option(Rows.key) => {
    let rec first_hole = (p: Proof.t) =>
      switch (p.term) {
      | EmptyHole => Some(p)
      | _ => List.find_map(~f=first_hole, Proof.children(p))
      };
    switch (List.find_map(~f=first_hole, steps), ListUtil.last_opt(steps)) {
    | (Some(hole), _) => Some((Proof.rep_id(hole), Incoming))
    | (None, Some(last)) => Some((Proof.rep_id(last), Outgoing))
    | (None, None) => None
    };
  };

  open Cursor;

  let get_cursor_info =
      (~inject: Update.t => Ui_effect.t(unit), ~focus: t, model: Model.t)
      : cursor(Update.t) =>
    switch (focus) {
    | Goal(key) =>
      switch (Model.find(key, model)) {
      | Some(local) =>
        let+ ci =
          CodeSelectable.Selection.get_cursor_info(
            ~inject=a => inject((key, Goal(a))),
            ~selection=(),
            local.goal.editor,
          );
        (key, Update.Goal(ci));
      | None => empty
      }
    | Box(key) =>
      switch (Model.find(key, model)) {
      | Some({box: Some({editor, _}), _}) =>
        let+ ci =
          CodeEditable.Selection.get_cursor_info(
            ~inject=a => inject((key, BoxEditor(a))),
            ~selection=(),
            editor,
          );
        (key, Update.BoxEditor(ci));
      | Some({box: None, _})
      | None => empty
      }
    | Splice(_) => empty
    };
};

module View = {
  /* The row's justification: the step's keyword, or the cited equality's
   * name. A one-step focus is drawn as its step. */
  let rec justification = (step: Proof.t): string =>
    switch (step.term) {
    | AxiomStep({equality, direction, _}) =>
      (direction == Left ? "← " : "")
      ++ (ProofSyntax.exp_to_name(equality) |> Option.value(~default=""))
    | AlgebriteStep(_) => "algebra"
    | EvalStep => "step"
    | Focus(_) =>
      Rows.single_step(step)
      |> Option.value_map(~default="focus", ~f=justification)
    | Related(relation, _) =>
      Rows.single_step(step)
      |> Option.value_map(
           ~default=Relation.token(relation),
           ~f=justification,
         )
    | Forall(_) => "forall"
    | Assume(_) => "assume"
    | Revert(_) => "revert"
    | Generalize(_) => "generalize"
    | Have(_) => "have"
    | Alias(_) => "alias"
    | Cases(_) => "cases"
    | Induction(_) => "induction"
    | EmptyHole
    | Invalid(_)
    | MultiHole(_)
    | Seq(_)
    | Parens(_) => ""
    };

  /* Whether the checker says cases are still to write on a split. */
  let cases_missing = (row: Rows.t): bool =>
    Picker.Patches.cases_missing(
      Option.value_map(row.entry, ~default=[], ~f=(e: ProofMap.entry) =>
        e.marks
      ),
    );

  /* A split's dark section, holding its bars and its cases' slots. While
   * cases are missing its bars and left edge are tinted as an error, and
   * once the last one is written they aren't. */
  let split_classes = (row: Rows.t): list(string) =>
    ["step-section", "arm"] @ (cases_missing(row) ? ["missing-cases"] : []);

  open WebUtil;

  type event =
    | MakeActive(Focus.t)
    | HideStepper
    /* Focus leaves the stepper for the editor holding the program. */
    | ReturnToEditor;

  let code = (~globals: Globals.t, any: Any.t) =>
    CodeViewable.view_any(
      ~globals,
      ~settings=CodeViewable.read_only_settings(globals.settings.core),
      any,
    );

  /* A dashed arrow from just under a part of a goal, `start` pixels from
   * the goal's first column, down and right to the middle of a box below,
   * `end_` pixels in: the write box's, and a focus's. */
  let curved_arrow = (~start: float, ~end_: float) =>
    Node.create_svg(
      "svg",
      ~attrs=[
        Attr.classes(["write-arrow"]),
        Attr.create("width", sprintf("%.0f", end_ +. 2.)),
        Attr.create("height", "62"),
      ],
      [
        Node.create_svg(
          "path",
          ~attrs=[
            Attr.create(
              "d",
              sprintf(
                "M %.1f 0 C %.1f 45, %.1f 55, %.1f 55 M %.1f 50 L %.1f 55 L %.1f 60",
                start,
                start,
                start +. 10.,
                end_,
                end_ -. 6.,
                end_,
                end_ -. 6.,
              ),
            ),
          ],
          [],
        ),
      ],
    );

  /* A drop-down of the relations a step can be written with, inside the
   * element that opens it. It shows while focus is in that element, over
   * the rows rather than among them, and a choice blurs the element,
   * which closes it. */
  module RelationMenu = {
    type t = {
      choices: list(Relation.t),
      written: option(Relation.t),
      /* None: the relation is left to be inferred. */
      choose: option(Relation.t) => Ui_effect.t(unit),
    };

    let close = () =>
      JsUtil.delay(0.0, () =>
        Js_of_ocaml.(
          Js.Opt.iter(Dom_html.document##.activeElement, el =>
            ignore(Js.Unsafe.coerce(el)##blur())
          )
        )
      );

    let view =
        (~classes, ~title, {choices, written, choose}: t, opener: Node.t) => {
      let item = (~title, label, relation) =>
        Node.div(
          ~attrs=[
            Attr.classes(
              ["relation-choice"]
              @ (
                Option.equal(Relation.equal, relation, written)
                  ? ["chosen"] : []
              ),
            ),
            Attr.title(title),
            Attr.on_click(_ => {
              close();
              choose(relation);
            }),
          ],
          label,
        );
      let choice = r =>
        item(
          ~title="Write " ++ Relation.token(r) ++ " before the step",
          [
            div_c("relation-glyph", [Node.text(Relation.glyph(r))]),
            Node.text(Relation.token(r)),
          ],
          Some(r),
        );
      let infer =
        item(
          ~title="Leave the relation to be inferred",
          [Node.text("infer")],
          None,
        );
      Node.div(
        ~attrs=[
          Attr.classes(classes @ ["has-menu"]),
          Attr.create("tabindex", "0"),
          Attr.title(title),
        ],
        [
          opener,
          div_c(
            "relation-menu",
            List.map(~f=choice, choices) @ (written == None ? [] : [infer]),
          ),
        ],
      );
    };
  };

  /* One row's chrome: the goal it starts from, then the step to the next
   * row. A plain step is the line between the two rows, with its lozenge
   * (the justification and a delete button) on it. A step with goals of
   * its own, or with side conditions shown open, opens its line into a
   * block holding them, with the lozenge on the block's top edge.
   *
   * The same syntax always takes the same space, so status never moves the
   * proof (no scroll jumps). It shows only on the lozenge, by its border,
   * and as a popup above it, hidden until the lozenge is clicked, holding
   * the message, any detail and the repair buttons. */
  module Row = {
    /* A lozenge: a step's justification, or a case's keyword. With
     * something to explain it reads as a button, and clicking it opens a
     * popup above it. The popup sits inside the focusable wrapper, so a
     * click on a repair button keeps focus within it (`:focus-within`
     * holds) and lands before the popup hides. */
    /* A relation between two goals, in the `≡` slot. Black when written,
     * grey when inferred, with a `?` when the goal below it is still to
     * reach. With a menu, a click on it opens the relations its step can
     * be written with. */
    let glyph =
        (
          ~hidden=false,
          ~pending=false,
          ~menu: option(RelationMenu.t)=None,
          {relation, written, wrong}: Rows.relation_to_above,
        ) => {
      let text = Node.text(Relation.glyph(relation) ++ (pending ? "?" : ""));
      let classes =
        ["equiv"]
        @ (written ? ["written"] : [])
        @ (wrong ? ["wrong"] : [])
        @ (hidden ? ["equiv-hidden"] : []);
      switch (menu) {
      | Some(menu) when !hidden =>
        RelationMenu.view(~classes, ~title="Change the relation", menu, text)
      | Some(_)
      | None => Node.div(~attrs=[Attr.classes(classes)], [text])
      };
    };

    let lozenge = (~popup: list(Node.t), label: Node.t) =>
      switch (popup) {
      | [] => div_c("step-justification-wrap", [label])
      | _ =>
        Node.div(
          ~attrs=[
            Attr.classes(["step-justification-wrap", "has-popup"]),
            Attr.create("tabindex", "0"),
          ],
          [div_c("step-error-popup", popup), label],
        )
      };

    let view =
        (
          ~globals: Globals.t,
          ~status: Rows.Status.t,
          /* Off for a chain's first row, which no step relates to one
           * above, and for a row with no goal to show: hidden rather than
           * removed, so the text stays aligned. */
          ~show_equiv: bool,
          /* The step above is broken, so the checker passed its goal
           * through unchanged: drawn faded, as a goal nothing has reached. */
          ~after_broken: bool=false,
          /* Why a blocked row has no goal. */
          ~blocked_note: string="Waiting on the step above.",
          /* The goal is what a form's body has still to prove: drawn
           * faded, with `≡?`. */
          ~pending: bool=false,
          /* How the goal relates to the one above it, and whether the
           * relation is written or inferred. */
          ~relation: Rows.relation_to_above=Rows.equal,
          ~relation_menu: option(RelationMenu.t)=None,
          /* The program is being checked again: drawn faded if the check
           * takes a while. */
          ~checking: bool=false,
          ~delete: option(Ui_effect.t(unit)),
          /* A pattern no case of a split covers, which its popup names. */
          ~missing: option(Any.t)=None,
          ~repair: list(Node.t)=[],
          ~editor_view: Node.t,
          ~justification: Node.t,
          /* Collapsed side conditions, drawn left of the lozenge. */
          ~dots: list(Node.t)=[],
          /* The sections of the step's block, if it has one. */
          ~block: option(list(Node.t))=None,
          (),
        ) => {
      let (row_classes, popup_body) =
        switch (status) {
        | Clean => (["ok"], [])
        | Pending => (["pending"], [])
        | Incomplete => (["incomplete"], [])
        | Broken(mark) => (
            ["broken"],
            ProofMarkView.message(~globals, ~missing?, mark) @ repair,
          )
        | Blocked => (["blocked"], [Node.text(blocked_note)] @ repair)
        };
      let justification = lozenge(~popup=popup_body, justification);
      let delete_button =
        switch (delete) {
        | Some(d) => [
            Widgets.button(
              ~clss=["step-delete"],
              ~tooltip="Delete this step",
              Icons.trash,
              _ =>
              d
            ),
          ]
        | None => []
        };
      let transition =
        div_c("step-transition", dots @ [justification] @ delete_button);
      let display = transition_in_display =>
        div_c(
          "step-display",
          [
            glyph(
              ~hidden=!show_equiv,
              ~pending,
              ~menu=relation_menu,
              relation,
            ),
            div_c("step-output", [editor_view]),
          ]
          @ transition_in_display,
        );
      let row_classes =
        row_classes
        @ (pending || checking ? ["goal-pending"] : [])
        @ (after_broken ? ["after-broken"] : [])
        @ (checking ? ["checking"] : []);
      switch (block) {
      | None => [
          Node.div(
            ~attrs=[Attr.classes(["step-border"] @ row_classes)],
            [display([transition])],
          ),
        ]
      | Some(sections) => [
          Node.div(
            ~attrs=[
              Attr.classes(["step-border", "has-block"] @ row_classes),
            ],
            [display([]), div_c("step-block", [transition] @ sections)],
          ),
        ]
      };
    };

    /* A row drawn for reading only, with no step below it. */
    let quiet = (~clss, ~equiv, content) =>
      Node.div(
        ~attrs=[Attr.classes(["step-border", clss])],
        [div_c("step-display", [equiv] @ content)],
      );

    let equiv_hidden = () => glyph(~hidden=true, Rows.equal);

    /* The `true` a chain aims at. */
    /* The `true` a step reaches when its arms take its goal over. */
    let reached_true = (~globals) =>
      quiet(
        ~clss="split-true",
        ~equiv=glyph(Rows.equal),
        [
          div_c(
            "step-output",
            [code(~globals, Exp(Exp.fresh(Atom(Bool(true)))))],
          ),
        ],
      );

    /* `relation`: the relation of the chain's steps so far, which the
     * chain is still to reach `true` by. */
    let target = (~globals, ~relation=Relation.Equal, ()) =>
      quiet(
        ~clss="target-step",
        ~equiv=
          glyph(
            ~pending=true,
            {
              ...Rows.equal,
              relation,
            },
          ),
        [
          div_c(
            "step-output",
            [code(~globals, Exp(Exp.fresh(Atom(Bool(true)))))],
          ),
        ],
      );

    /* The repairs a broken step offers beyond what its line has (the
     * line already deletes it): for an axiom that doesn't apply, trying
     * the other direction, unless steps are written out, as that is a step
     * to take; for a split whose cases miss a pattern, adding a case. */
    let repairs =
        (
          ~settings: CoreSettings.t,
          ~edit_syntax: Picker.Patches.patch => Ui_effect.t(unit),
          /* The step's goal, which the repairs are checked from. */
          ~goal: option(Picker.Goal.t),
          ~proof_map: ProofMap.t,
          status: Rows.Status.t,
          step: Proof.t,
        )
        : list(Node.t) => {
      let button = (~tooltip, label, patch) =>
        Widgets.button(~clss=["proof-button"], ~tooltip, Node.text(label), _ =>
          edit_syntax(patch)
        );
      switch (status) {
      | Broken(mark) =>
        let flip =
          switch (mark) {
          | RuleDoesNotApply(_) when !settings.evaluation.write_out_steps =>
            Option.bind(goal, ~f=goal =>
              Picker.Patches.flip_direction(
                ~statics=Picker.Goal.statics(goal),
                ~proof_map,
                step,
              )
            )
            |> Option.map(
                 ~f=
                   button(
                     ~tooltip="Apply the equality in the other direction",
                     "Try other direction",
                   ),
               )
            |> Option.to_list
          | _ => []
          };
        let add_case =
          (
            Picker.Patches.cases_missing([mark])
              ? Picker.Patches.add_case(step) : None
          )
          |> Option.map(
               ~f=button(~tooltip="Add a case to fill in", "Add case"),
             )
          |> Option.to_list;
        flip @ add_case;
      | Clean
      | Incomplete
      | Blocked
      | Pending => []
      };
    };
  };

  /* A side condition: a circle on a line, which opens into a section
   * holding a read-only stepper from its goal to `true`. A closed one
   * shows how the checker closed it; a pending one's `?` row holds the
   * exits that discharge it. A step's circles sit on its line. */
  module Condition = {
    /* The circle's icon and the section's label. */
    let kind = (kind: Obligation.kind): (string, string) =>
      switch (kind) {
      | Definedness => ("÷", "definedness")
      | Premise => ("⇒", "premise")
      | Citation => ("↗", "unfinished theorem")
      | Standardness => ("!!", "standardness")
      };

    let dot = (~toggle: Ui_effect.t(unit), ob: Obligation.t) => {
      let (icon, label) = kind(ob.kind);
      let unproven = Obligation.is_pending(ob);
      Node.div(
        ~attrs=[
          Attr.classes(
            ["condition-dot"]
            @ (unproven ? ["unproven"] : [])
            @ (
              switch (ob.kind) {
              | Citation => ["citation"]
              | Standardness => ["standardness"]
              | Definedness
              | Premise => []
              }
            ),
          ),
          Attr.title(
            "Side condition, "
            ++ label
            ++ (unproven ? ", unproven" : "")
            ++ ". Click to show it.",
          ),
          Attr.on_click(_ => toggle),
        ],
        [Node.text(icon)],
      );
    };

    let view =
        (
          ~globals: Globals.t,
          ~edit_syntax: Picker.Patches.patch => Ui_effect.t(unit),
          ~exits: list(Obligations.Exits.t),
          ~toggle: Ui_effect.t(unit),
          ob: Obligation.t,
        ) => {
      let (_, label) = kind(ob.kind);
      let code = code(~globals);
      let goal = ob.goal;
      let truth = Exp.fresh(Atom(Bool(true)));
      /* Closed by evaluating it or citing a fact, so the step acts on all
       * of the goal. */
      let closed = justification =>
        Row.view(
          ~globals,
          ~status=Clean,
          ~show_equiv=false,
          ~delete=None,
          ~editor_view=div_c("step-acts-on-whole", [code(Exp(goal))]),
          ~justification=Node.text(justification),
          (),
        )
        @ [
          Row.quiet(
            ~clss="condition-closed",
            ~equiv=Row.glyph(Rows.equal),
            [div_c("step-output", [code(Exp(truth))])],
          ),
        ];
      let exit = (e: Obligations.Exits.t) =>
        Node.button(
          ~attrs=
            (
              switch (e.patch) {
              | Some(patch) => [
                  Attr.classes(["condition-exit"]),
                  Attr.on_click(_ => edit_syntax(patch)),
                ]
              | None => [
                  Attr.classes(["condition-exit", "disabled"]),
                  Attr.disabled,
                ]
              }
            )
            @ [Attr.title(e.title)],
          [Node.text(e.label)],
        );
      /* A `!!` closed by a quantified fact holds as an instance of it. */
      let is_quantified = (fact: Exp.t) =>
        switch (Exp.term_of(ProofSyntax.unwrap(fact))) {
        | Forall(_) => true
        | _ => false
        };
      let rows =
        switch (ob.discharge, Obligation.remote_fact(ob)) {
        | (Remote(_), Some((name, fact)))
            when
              Poly.equal(ob.kind, Obligation.Standardness)
              && is_quantified(fact) =>
          closed("an instance of " ++ name)
        | (Remote(_), Some((name, _))) => closed(name)
        | (Remote(_), None) => closed("a fact in scope")
        | (Evaluated, _) => closed("by evaluation")
        /* TODO: a `?` here holds a write box once a side condition can be
         * proved in place (`with <condition> by <proof>`). */
        | (Pending, _) => [
            Row.quiet(
              ~clss="condition-goal",
              ~equiv=Row.glyph(Rows.equal),
              [div_c("step-output", [code(Exp(goal))])],
            ),
            Row.quiet(
              ~clss="condition-missing",
              ~equiv=Row.equiv_hidden(),
              [
                div_c("step-unknown", [Node.text("?")]),
                switch (exits) {
                | [] =>
                  div_c("condition-hint", [Node.text("Not proven yet.")])
                | [_, ..._] =>
                  div_c("condition-exits", List.map(~f=exit, exits))
                },
              ],
            ),
            Row.target(~globals, ()),
          ]
        };
      div_c(
        "step-section condition",
        [
          Node.div(
            ~attrs=[
              Attr.classes(["step-section-bar"]),
              Attr.title("Click to collapse"),
              Attr.on_click(_ => toggle),
            ],
            [Node.text(label)],
          ),
          div_c("step-slot", [div_c("stepper cell-result", rows)]),
        ],
      );
    };
  };

  /* Runs the write box's search a slice at a time. Each render of a new
   * generation of a running search asks for one more slice, after the
   * browser has had its turn, so typing never waits on the search. A new
   * search waits a moment first, in case the user is still typing. */
  module SearchSlices = {
    module Spec = {
      module State = Unit;
      module Input = {
        type t = {
          generation: int,
          fresh: bool,
          slice: Ui_effect.t(unit),
        };
        let sexp_of_t = (input: t) =>
          Sexplib0.Sexp.Atom(string_of_int(input.generation));
        let combine = (_, latest) => latest;
      };
      let ask = (input: Input.t) =>
        JsUtil.delay(input.fresh ? 150. : 0., () =>
          Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(input.slice)
        );
      let init = (_, _) => ();
      let on_mount = (input, (), _) => ask(input);
      let update = (~old_input: Input.t, ~new_input: Input.t, (), _) =>
        if (old_input.generation != new_input.generation) {
          ask(new_input);
        };
      let destroy = (_, (), _) => ();
    };
    include Virtual_dom.Vdom.Attr.Hooks.Make(Spec);
  };

  /* Tells the box when typing has paused: 500 ms after its last edit. */
  module Pause = {
    module Spec = {
      module State = Unit;
      module Input = {
        type t = {
          edits: int,
          paused: Ui_effect.t(unit),
        };
        let sexp_of_t = (input: t) =>
          Sexplib0.Sexp.Atom(string_of_int(input.edits));
        let combine = (_, latest) => latest;
      };
      let wait = (input: Input.t) =>
        JsUtil.delay(500., () =>
          Virtual_dom.Vdom.Effect.Expert.handle_non_dom_event_exn(
            input.paused,
          )
        );
      let init = (_, _) => ();
      let on_mount = (input, (), _) => wait(input);
      let update = (~old_input: Input.t, ~new_input: Input.t, (), _) =>
        if (old_input.edits != new_input.edits) {
          wait(new_input);
        };
      let destroy = (_, (), _) => ();
    };
    include Virtual_dom.Vdom.Attr.Hooks.Make(Spec);
  };

  /* Gives the focused box DOM focus when it is drawn or starts showing its
   * editor, unless DOM focus is already there. A write moves focus to a
   * box drawn only after the write's reparse, under a new key, which
   * nothing else would focus. */
  module DomFocus = {
    module Spec = {
      module State = Unit;
      module Input = {
        type t = {
          focused: bool,
          key: Rows.key,
          /* Whether the box shows its editor, which takes focus from the
           * box when it appears. */
          editing: bool,
        };
        let sexp_of_t = (input: t) =>
          Sexplib0.Sexp.Atom(
            Id.to_string(fst(input.key))
            ++ string_of_bool(input.focused)
            ++ string_of_bool(input.editing),
          );
        let combine = (_, latest) => latest;
      };
      let take = (elem: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) =>
        JsUtil.delay(
          0.,
          () => {
            open Js_of_ocaml;
            /* The Step tab has no editor, so the box itself takes focus. */
            let target =
              Js.Opt.get(elem##querySelector(Js.string(".code-editor")), () =>
                elem
              );
            let inside =
              switch (Js.Opt.to_option(Dom_html.document##.activeElement)) {
              | Some(active) =>
                Js.to_bool(
                  Js.Unsafe.meth_call(
                    target,
                    "contains",
                    [|Js.Unsafe.inject(active)|],
                  ),
                )
              | None => false
              };
            if (!inside) {
              Js.Unsafe.meth_call(
                target,
                "focus",
                [|
                  Js.Unsafe.obj([|
                    ("preventScroll", Js.Unsafe.inject(Js._true)),
                  |]),
                |],
              );
            };
          },
        );
      let init = (_, _) => ();
      let on_mount = (input: Input.t, (), elem) =>
        if (input.focused) {
          take(elem);
        };
      let update = (~old_input: Input.t, ~new_input: Input.t, (), elem) =>
        if (new_input.focused
            && (
              !old_input.focused
              || old_input.key != new_input.key
              || old_input.editing != new_input.editing
            )) {
          take(elem);
        };
      let destroy = (_, (), _) => ();
    };
    include Virtual_dom.Vdom.Attr.Hooks.Make(Spec);
  };

  /* The write box, under the goal of an unfinished chain, with its tabs
   * above it. */
  module Box = {
    let label = (tab: Model.tab) =>
      switch (tab) {
      | Write => "Write"
      | Step => "Step"
      | Strategy => "Strategy"
      };

    /* The tab the user picked, or the stepper's default, its first. */
    let current = (~tabs: list(Model.tab), box: Model.box): Model.tab =>
      switch (box.tab, tabs) {
      | (Some(tab), _) when List.mem(tabs, tab, ~equal=Poly.equal) => tab
      | (_, [first, ..._]) => first
      | (_, []) => Write
      };

    /* The first and last columns of the goal's selected part, on its
     * first line. */
    let columns = (goal: Picker.Goal.t): option((int, int)) => {
      open OptUtil.Syntax;
      let editor = goal.editor.editor;
      let measured = Haz3lcore.CachedSyntax.measured(editor.syntax);
      let segment = editor.state.zipper.selection.content;
      let* first = ListUtil.hd_opt(segment);
      let+ last = ListUtil.last_opt(segment);
      let start =
        Haz3lcore.Measured.find_p(~msg="Box.columns", first, measured).origin;
      let end_ =
        Haz3lcore.Measured.find_p(~msg="Box.columns", last, measured).last;
      (start.col, end_.row == start.row ? end_.col : start.col + 1);
    };

    /* A use's step, as written: `rewrite name` or `rewriteleft name`. */
    let rule_label = (step: Proof.t) =>
      switch (Rows.single_step(step) |> Option.value(~default=step)) {
      | {term: AxiomStep({direction, equality, _}), _} =>
        (direction == Left ? "rewriteleft " : "rewrite ")
        ++ (ProofSyntax.exp_to_name(equality) |> Option.value(~default=""))
      | _ => ""
      };

    /* What the box's search says: still looking until it has finished
     * and typing has paused, so a half-typed goal never shows red. */
    let verdict = (box: Model.box): option(StepSearch.status) =>
      switch (box.search) {
      | Some({status: NotFound, _}) when !box.paused => Some(Searching)
      | Some({status, _}) => Some(status)
      | None => None
      };

    let keycap = name => div_c("box-key", [Node.text(name)]);

    /* The relation the box writes before its steps, faded while only
     * offered. A click opens the relations to choose from. */
    let prefix_view =
        (
          ~inject: Update.action => Ui_effect.t(unit),
          ~offered: option(Relation.t),
          goal: Picker.Goal.t,
        ) => {
      let view = (~written, relation) =>
        RelationMenu.view(
          ~classes=["box-prefix"] @ (written ? ["written"] : []),
          ~title="Choose the relation the box writes its steps with",
          {
            choices: Rows.choices(goal.asked),
            written: goal.prefix,
            choose: r => inject(Prefix(r)),
          },
          Node.text(Relation.token(relation)),
        );
      switch (goal.prefix, offered) {
      | (Some(r), _) => [view(~written=true, r)]
      | (None, Some(r)) => [view(~written=false, r)]
      | (None, None) => []
      };
    };

    /* A key with no modifiers held. */
    let plain = (name, key: Key.t) =>
      switch (key) {
      | {key: D(k), shift: Up, meta: Up, ctrl: Up, alt: Up, _} =>
        String.equal(k, name)
      | _ => false
      };

    let view =
        (
          ~globals: Globals.t,
          ~key: Rows.key,
          /* The first is the stepper's default. */
          ~tabs: list(Model.tab),
          ~inject: Update.action => Ui_effect.t(unit),
          ~write: Picker.pick => Ui_effect.t(unit),
          /* Writes the steps the search found, one row each. */
          ~write_steps: list(Proof.t) => Ui_effect.t(unit),
          ~take_focus: Ui_effect.t(unit),
          ~focused: bool,
          /* Escape takes focus out of the box. */
          ~escape: Ui_effect.t(unit),
          /* The columns of the goal's selected part, when the box writes
           * its replacement: the box moves right of it, with an arrow
           * from it. */
          ~replacing: option((int, int)),
          /* The relation offered as the steps' prefix (`Rows.offered`). */
          ~offered: option(Relation.t),
          box: Model.box,
          goal: Picker.Goal.t,
        )
        : Node.t => {
      let tab = current(~tabs, box);
      let code = (e: Exp.t) => code(~globals, Exp(e));
      let tab_bar =
        div_c(
          "box-tabs",
          List.map(
            ~f=
              t =>
                Node.div(
                  ~attrs=[
                    Attr.classes(["box-tab"] @ (t == tab ? ["on"] : [])),
                    Attr.on_click(_ => inject(Tab(t))),
                  ],
                  [Node.text(label(t))],
                ),
            tabs,
          ),
        );
      let input = () => {
        let empty = Model.is_empty(box);
        let ghost = empty ? box.ghost : None;
        let found =
          switch (box.search) {
          | Some({status: Found([_, ..._] as steps), _}) => Some(steps)
          | Some({status: Found([]) | Searching | NotFound, _})
          | None => None
          };
        let (items, highlighted) = Update.listing(goal, box);
        let take = (item: StepSearch.item) =>
          switch (item) {
          | Complete(name) => inject(Complete(name))
          | Use(use) => write_steps([use.step])
          | Reach(steps) => write_steps(steps)
          };
        let highlighted_item =
          Option.bind(highlighted, ~f=i => List.nth(items, i));
        let count = List.length(items);
        let keys = (key: Key.t) =>
          switch (ghost, highlighted_item, found) {
          | (Some(ghost), _, _) when plain("Tab", key) =>
            Some(write(ghost.pick))
          | (_, Some(Complete(name)), _) when plain("Tab", key) =>
            Some(inject(Complete(name)))
          | (_, Some(item), _) when plain("Tab", key) => Some(take(item))
          /* Tab never leaves the box, so that pressing it again while the
           * proof is rechecked doesn't walk into the page. */
          | _ when plain("Tab", key) => Some(Ui_effect.Ignore)
          | _ when plain("Escape", key) => Some(escape)
          /* The arrows choose among the items, and so don't move between
           * the box's lines while there are any. */
          | _ when plain("ArrowDown", key) && count > 0 =>
            let next =
              Option.value_map(highlighted, ~default=0, ~f=i => i + 1);
            Some(inject(Choose(Some(min(next, count - 1)))));
          | _ when plain("ArrowUp", key) && count > 0 =>
            Some(
              inject(
                Choose(
                  switch (highlighted) {
                  | Some(i) when i > 0 => Some(i - 1)
                  | Some(_)
                  | None => None
                  },
                ),
              ),
            )
          | (_, Some(item), _) when plain("Enter", key) =>
            Some(take(item))
          | (_, None, Some(steps)) when plain("Enter", key) =>
            Some(write_steps(steps))
          /* With nothing found, Enter does nothing. Shift+Enter still
           * breaks the line. */
          | _ when plain("Enter", key) => Some(Ui_effect.Ignore)
          | _ => None
          };
        let editor =
          CodeEditable.View.view(
            ~globals,
            ~signal=
              fun
              | MakeActive => take_focus,
            ~edit_mode=
              EditMode.Editable({
                inject: a => inject(BoxEditor(a)),
                escape: _ => Ui_effect.Ignore,
                take_focus: _ => Ui_effect.Ignore,
                focus: focused ? Some() : None,
              }),
            ~dynamics=Dynamics.Map.empty,
            ~keys,
            box.editor,
          );
        let named =
          switch (Update.typed_name(box.editor)) {
          | Some(name) =>
            List.Assoc.find(
              StepSearch.names(goal),
              name,
              ~equal=String.equal,
            )
            |> Option.map(~f=kind =>
                 switch (kind) {
                 | `Scope => "a fact in scope"
                 | `Axiom => "an axiom"
                 }
               )
          | None => None
          };
        let (ghost, hint) =
          switch (ghost, named, verdict(box)) {
          | (Some(g), _, _) => (
              [div_c("box-ghost", [code(Update.shown_ghost(goal, g))])],
              [keycap("Tab"), Node.text(g.rule)],
            )
          | (None, Some(kind), _) => ([], [Node.text(kind)])
          | (None, None, Some(Found([_, ..._]))) => (
              [],
              [keycap("Enter")],
            )
          | (None, None, Some(NotFound)) => (
              [],
              /* No Enter keycap: with nothing found, Enter does nothing. */
              [
                div_c(
                  "box-hint-none",
                  [
                    Node.text(
                      globals.settings.core.evaluation.write_out_steps
                        ? "not one step away: write the step between"
                        : "nothing proves this step",
                    ),
                  ],
                ),
              ],
            )
          | (None, None, Some(Found([]))) => (
              [],
              [Node.text("the goal already")],
            )
          | (None, None, Some(Searching) | None) => ([], [])
          };
        let slices =
          Model.running(box)
            ? Attr.create_hook(
                "write-box-search",
                SearchSlices.create({
                  generation: box.generation,
                  fresh:
                    switch (box.search) {
                    | Some(search) =>
                      search.checks == 0 && search.expanding == None
                    | None => false
                    },
                  slice: inject(SearchSlice(box.generation)),
                }),
              )
            : Attr.empty;
        let item = (i, item: StepSearch.item) =>
          Node.div(
            ~attrs=[
              Attr.classes(
                ["box-item"] @ (highlighted == Some(i) ? ["on"] : []),
              ),
              Attr.on_click(_ => Ui_effect.Many([take_focus, take(item)])),
            ],
            switch (item) {
            | Complete(name) => [
                code(Exp.fresh(Var(name))),
                div_c(
                  "box-item-note",
                  [
                    Node.text(
                      switch (
                        List.Assoc.find(
                          StepSearch.names(goal),
                          name,
                          ~equal=String.equal,
                        )
                      ) {
                      | Some(`Axiom) => "axiom"
                      | Some(`Scope)
                      | None => "in scope"
                      },
                    ),
                  ],
                ),
              ]
            | Reach(steps) => [
                switch (Update.wanted(box.editor)) {
                | Some(typed) => code(typed)
                | None => Node.none
                },
                div_c(
                  "box-item-rule",
                  [
                    Node.text(
                      String.concat(
                        ~sep=" · ",
                        List.map(~f=justification, steps),
                      ),
                    ),
                  ],
                ),
              ]
            | Use(use) => [
                code(
                  Update.shown_result(
                    goal,
                    ~acts_on=Some(use.part),
                    use.result,
                  ),
                ),
                div_c("box-item-rule", [Node.text(rule_label(use.step))]),
              ]
            },
          );
        [
          Node.div(
            ~attrs=[
              Attr.classes(["box-input"]),
              slices,
              box.paused
                ? Attr.empty
                : Attr.create_hook(
                    "write-box-pause",
                    Pause.create({
                      edits: box.edits,
                      paused: inject(Paused(box.edits)),
                    }),
                  ),
            ],
            prefix_view(~inject, ~offered, goal)
            @ [
              /* Long text scrolls sideways in the box, as a cell's code
               * does, the caret kept in view. */
              Node.div(
                ~attrs=[
                  Attr.classes(
                    ["box-editor", JsUtil.CodeScroll.class_name]
                    @ (empty ? ["empty"] : []),
                  ),
                ],
                [editor] @ ghost,
              ),
              div_c("box-hint", hint),
            ],
          ),
        ]
        @ (
          items == [] ? [] : [div_c("box-items", List.mapi(~f=item, items))]
        );
      };
      let strategies = () => {
        let button = (~clss=[], ~tooltip, contents, effect) =>
          Node.div(
            ~attrs=[
              Attr.classes(["strategy-button"] @ clss),
              Attr.title(tooltip),
              Attr.on_click(_ => effect),
            ],
            contents,
          );
        /* A strategy is an occasional intervention: after one, the box
         * goes back to writing steps. */
        let write_whole = term =>
          Ui_effect.Many([
            inject(Tab(Write)),
            write({
              at: None,
              step: Proof.fresh(term),
            }),
          ]);
        let strategy = (~intro, s: Picker.Strategies.strategy) =>
          button(
            ~clss=intro ? ["intro"] : [],
            ~tooltip=s.tooltip,
            [Node.text(s.label)],
            write_whole(s.writes),
          );
        let intros = Picker.Strategies.intros(goal);
        div_c(
          "strategy-buttons",
          List.map(~f=strategy(~intro=true), intros)
          @ (intros == [] ? [] : [div_c("strategy-separator", [])])
          @ List.map(
              ~f=strategy(~intro=false),
              Picker.Strategies.general(goal),
            ),
        );
      };
      /* In pixels from the goal's first column, which the box's text
       * lines up with. The arrow starts just under the goal and ends at
       * the middle of the box's input, 55px further down. */
      let (shift, arrow) =
        switch (replacing) {
        | Some((left, right)) =>
          let col = c => float_of_int(c) *. globals.font_metrics.col_width;
          let start = (col(left) +. col(right)) /. 2.;
          let end_ = col(right) +. 10.;
          (
            [Attr.create("style", sprintf("--shift: %.1fpx", end_ +. 4.))],
            [curved_arrow(~start, ~end_)],
          );
        | None => ([], [])
        };
      /* Keys the box's editor doesn't get: one that arrives before the
       * click into the box has made it the focused editor, and any on the
       * Step tab, which has no editor. Typing there switches to Write. */
      let outer_keys =
        focused && tab != Step
          ? Attr.empty
          : Key.listener(~f=key =>
              switch (key) {
              | {key: D(text), meta: Up, ctrl: Up, alt: Up, _}
                  when String.length(text) == 1 =>
                Ui_effect.Many([
                  Virtual_dom.Vdom.Effect.Prevent_default,
                  Virtual_dom.Vdom.Effect.Stop_propagation,
                  inject(Tab(Write)),
                  take_focus,
                  inject(BoxEditor(Perform(Insert(text)))),
                ])
              | _ when focused && plain("Escape", key) => escape
              | _ when focused && plain("Tab", key) => Virtual_dom.Vdom.Effect.Prevent_default
              | _ => Ui_effect.Ignore
              }
            );
      Node.div(
        ~attrs=
          [
            Attr.classes(
              ["write-box"] @ (replacing == None ? [] : ["replacing"]),
            ),
            outer_keys,
            Attr.create_hook(
              "write-box-focus",
              DomFocus.create({
                focused,
                key,
                editing: tab == Write,
              }),
            ),
            ...shift,
          ]
          @ (tab == Step ? [Attr.tabindex(-1)] : []),
        /* The arrow, positioned, goes last, so that it coming or going
         * leaves the box's editor in place, and with it DOM focus. */
        [
          tab_bar,
          div_c(
            "box-body",
            switch (tab) {
            | Write => input()
            | Step => []
            | Strategy => [strategies()]
            },
          ),
        ]
        @ arrow,
      );
    };
  };

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~inject: Update.t => Ui_effect.t(unit),
        ~selected: option(Focus.t),
        ~is_toplevel: bool,
        /* Writes a patch into the proof text. */
        ~edit_syntax: Picker.Patches.patch => Ui_effect.t(unit),
        /* The editor holding the proof text, which the sub-editors splice
         * into. */
        ~backing: CodeEditable.Channel.t,
        /* The statics of the proof text. */
        ~info_map: Statics.Map.t,
        ~proof_map: ProofMap.t,
        /* What a pending side condition offers to discharge it. */
        ~exits: Obligation.t => list(Obligations.Exits.t),
        proof: Proof.t,
        model: Model.t,
      )
      : list(Node.t) => {
    let take_focus = f => signal(MakeActive(f));
    let focused = f => selected == Some(f);
    let code = code(~globals);
    /* The parts of a block's bar: the step's keyword, the plain words of
     * its sentence, and code the checker derived. */
    let bar_keyword = text => div_c("step-arm-keyword", [Node.text(text)]);
    let bar_word = text => div_c("step-arm-word", [Node.text(text)]);
    let derived = any => div_c("step-arm-code", [code(any)]);
    let derived_name = name => derived(Exp(Exp.fresh(Var(name))));
    /* `: <type>`, the type the statics gave the term `id`. */
    let typed_of = (id: Id.t) =>
      switch (Statics.Map.ty_of(id, info_map)) {
      | Some(ty) => [bar_word(":"), derived(Typ(ty))]
      | None => []
      };
    /* `: <type>` for a variable a step binds, as its body's first row
     * sees it: the statics give a proof's binder no type of its own. */
    let typed_var = (p: Pat.t, rows: list(Rows.t)) =>
      switch (Pat.get_var(p), rows) {
      | (Some(x), [first, ..._]) =>
        Rows.ctx(first)
        |> Option.bind(_, ~f=ctx =>
             Ctx.lookup_var(SemanticCtx.get_ctx(ctx), x)
           )
        |> Option.map(~f=(entry: Ctx.var_entry) =>
             [bar_word(":"), derived(Typ(entry.typ))]
           )
        |> Option.value(~default=[])
      | _ => []
      };
    /* Punctuation that hugs the word before it: `,` and `)`. */
    let bar_punct = text =>
      div_c("step-arm-word step-arm-punct", [Node.text(text)]);
    /* The steps written for `steps` at `row`: bridged to the step after a
     * hole, with each focus's selector generalized. */
    let final_steps = (row: Rows.t, steps: list(Proof.t)) =>
      switch (Model.find(row.key, model)) {
      | Some(local) =>
        StepSearch.Bridge.steps(
          ~algebra=RewriteChecker.check_rewrite,
          ~proof,
          local.goal,
          row,
          steps,
        )
        |> StepSearch.generalized(local.goal)
        |> List.map(~f=Picker.Goal.as_written(local.goal))
      | None => steps
      };
    /* Writes `steps` after `row`'s goal with `patch`, forcing the record
     * open, or the rows just written would not be on screen. Focus goes
     * to the box where the proof goes on, with the tab of the box written
     * from, so that the next step is written the same way. */
    let write_patch = (row: Rows.t, steps: list(Proof.t), patch) => {
      let next = Focus.after_write(steps);
      let carry =
        switch (next) {
        | Some(next) => [inject((row.key, Wrote(next)))]
        | None => []
        };
      let focus =
        switch (next) {
        | Some(next) => [take_focus(Box(next))]
        | None => []
        };
      Ui_effect.Many(
        [globals.inject_global(Set(Evaluation(ForceShowRecord)))]
        @ carry
        @ [edit_syntax(patch)]
        @ focus,
      );
    };
    /* A form with an argument to fill in takes the caret into it instead of
     * the box: the backing editor's caret moves into the new argument (a
     * sub-editor takes no edits, and draws no caret, while the caret is
     * outside it), the new step's sub-editor takes focus, and DOM focus
     * follows after the render, as the click left it on the button. */
    let write = (row: Rows.t, pick: Picker.pick) => {
      let step = pick.step;
      let steps = final_steps(row, [Picker.focused(pick)]);
      let into = (patch, id, slot: Focus.slot) =>
        Ui_effect.Many([
          globals.inject_global(Set(Evaluation(ForceShowRecord))),
          edit_syntax(patch),
          backing.inject(Perform(Move(Goal(TileId(id))))),
          take_focus(Splice(Proof.rep_id(step), slot)),
          Ui_effect.of_sync_fun(
            () => Haz3lcore.FocusEffect.schedule_cell(),
            (),
          ),
        ]);
      switch (
        Picker.write_steps(row, steps),
        pick.at,
        Picker.Terms.arg_id(step.term),
        step.term,
      ) {
      | (None, _, _, _) => Ui_effect.Ignore
      /* The bar of an `assume` or `have` has a box to type the
       * proposition into only while it is a hole; once written, the bar
       * names the fact. */
      | (
          Some(patch),
          None,
          Some(arg_id),
          Assume({term: EmptyHole, _}, _, _) |
          Have({term: EmptyHole, _}, _, _, _),
        ) =>
        into(patch, arg_id, Arg)
      | (Some(patch), None, Some(_), Assume(_) | Have(_)) =>
        write_patch(row, steps, patch)
      | (Some(patch), None, Some(arg_id), _) => into(patch, arg_id, Arg)
      /* A split on a scrutinee still to fill in has no case, and so no
       * box, yet. */
      | (
          Some(patch),
          None,
          None,
          Cases({term: EmptyHole, _} as scrut, []) |
          Induction({term: EmptyHole, _} as scrut, []),
        ) =>
        into(patch, Exp.rep_id(scrut), Scrut)
      | (Some(patch), None, None, _)
      | (Some(patch), Some(_), _, _) => write_patch(row, steps, patch)
      };
    };
    let write_steps = (row: Rows.t, steps: list(Proof.t)) => {
      let steps = final_steps(row, steps);
      switch (Picker.write_steps(row, steps)) {
      | Some(patch) => write_patch(row, steps, patch)
      | None => Ui_effect.Ignore
      };
    };
    /* A slice of the proof text, edited in place in the backing editor.
     * Read-only while the slice can't be found there (the statics lagging
     * an edit). */
    let splice = (~step: Proof.t, ~slot: Focus.slot, ~target, fallback: Any.t) => {
      let focus = Focus.Splice(Proof.rep_id(step), slot);
      div_c(
        "inline-editor-wrapper",
        [
          switch (SubEditor.mk(backing.model.editor, ~target)) {
          | Some(sub) =>
            CodeEditable.View.view_sub(
              ~globals,
              ~channel=backing,
              ~take_focus=take_focus(focus),
              ~focused=focused(focus),
              sub,
            )
          | None => div_c("proof-form-arg-static", [code(fallback)])
          },
        ],
      );
    };
    /* The goal's editor. With `hints`, the steps it offers are
     * highlighted, and a click on one takes it. */
    /* With `into_box`, what is typed goes to the row's write box, which
     * writes the selected part's replacement. */
    let goal_editor =
        (
          ~hints: bool,
          ~previewing: bool,
          ~into_box,
          row: Rows.t,
          local: Model.local,
        ) => {
      let keys = (key: Key.t) =>
        switch (key) {
        /* With a selection, Escape clears it. */
        | {key: D("Escape"), shift: Up, meta: Up, ctrl: Up, alt: Up, _}
            when Picker.Goal.selected(local.goal) == None =>
          Some(signal(ReturnToEditor))
        | {key: D(text), meta: Up, ctrl: Up, alt: Up, _}
            when into_box && String.length(text) == 1 =>
          Some(
            Ui_effect.Many([
              take_focus(Box(row.key)),
              inject((row.key, BoxEditor(Perform(Insert(text))))),
              Ui_effect.of_sync_fun(
                () => Haz3lcore.FocusEffect.schedule_cell(),
                (),
              ),
            ]),
          )
        | _ => None
        };
      let goal = local.goal;
      let write_opt = pick =>
        pick
        |> Option.map(~f=write(row))
        |> Option.value(~default=Ui_effect.Ignore);
      let inputs: Drawn.inputs = {
        editor: {
          editor: goal.editor,
          deco: local.deco,
          hints,
          /* The selected part the box writes a replacement for is
           * underlined as a focus's part is. */
          replacing: into_box,
          previewing,
        },
        focused: focused(Goal(row.key)),
        settings: globals.settings,
        font_metrics: globals.font_metrics,
        meta_down: globals.meta_down,
        color_highlights: globals.color_highlights,
      };
      Drawn.view(
        row.key,
        inputs,
        {
          signal:
            fun
            | MakeActive => take_focus(Goal(row.key))
            | TakeStep(idx) => write_opt(Picker.take_step(goal, idx))
            | Refl(idx) =>
              write_opt(
                Option.bind(
                  ~f=Picker.Goal.refl_at(goal),
                  List.nth(goal.refls, idx),
                ),
              ),
          inject: a => inject((row.key, Goal(a))),
          keys,
        },
        ({signal, inject, keys}) =>
        StepperEditor.View.view(
          ~globals,
          ~signal,
          ~inject,
          ~selected=inputs.focused,
          ~keys,
          inputs.editor,
        )
      );
    };
    let goal_view =
        (
          ~hints,
          ~previewing=false,
          ~into_box=false,
          ~prev_broken,
          row: Rows.t,
        ) =>
      switch (Model.find(row.key, model)) {
      | Some(local) =>
        goal_editor(
          ~hints=hints && prev_broken == None,
          ~previewing,
          ~into_box,
          row,
          local,
        )
      | None => div_c("step-placeholder", [])
      };
    let checking = (row: Rows.t) =>
      switch (Model.find(row.key, model)) {
      | Some(local) => local.checking
      | None => false
      };
    let controls = (~top) =>
      top && is_toplevel
        ? [
          Widgets.button(Icons.gear, _ =>
            globals.inject_global(Set(Evaluation(ShowSettings)))
          ),
          Widgets.toggle(
            ~tooltip="Show History",
            "h",
            globals.settings.core.evaluation.stepper_history,
            _ =>
            globals.inject_global(Set(Evaluation(ShowRecord)))
          ),
          Widgets.toggle(~tooltip="Show Stepper", "s", true, _ =>
            signal(HideStepper)
          ),
        ]
        : [];
    let tabs = Model.tabs(~settings=globals.settings.core, ~cell=is_toplevel);
    /* A chain's rows, then, until they reach it, the `true` a proof aims
     * at: a quiet row shaped like a step row, so the chain reads evenly. A
     * focus's chain rewrites part of a goal, so it aims at nothing. */
    /* A step whose arms take its goal over (a split's cases, a form's
     * body) steps to `true`: what is left to prove is in the arms. So the
     * row after it is always `≡ true`, whether or not the arms are
     * finished or the step is broken (its status is on its lozenge), and
     * the chain aims at nothing more. */
    let after_split = (above: option(Rows.t)) =>
      switch (above) {
      | Some(above) => Rows.hands_off_goal(above)
      | None => false
      };
    let ends_in_split = (rows: list(Rows.t)) =>
      switch (List.rev(rows)) {
      | [{kind: End, _}, above, ..._] => after_split(Some(above))
      | _ => false
      };
    let unreached_note = unreached =>
      unreached
        ? Some("Nothing reaches this step: the split above isn't checked.")
        : None;
    /* `unreached`: the rows are a case of a split the checker refused, so
     * nothing will give them goals. */
    let rec chain =
            (
              ~top=false,
              ~target=!is_toplevel,
              ~unreached=false,
              rows: list(Rows.t),
            )
            : list(Node.t) => [
      Node.div(
        ~attrs=[Attr.classes(["stepper", "cell-result"])],
        rows_view(~top, ~unreached, ~prev_broken=None, rows)
        @ (
          target
          && !ProofCheck.is_true(Rows.reached(rows))
          && !ends_in_split(rows)
            ? [Row.target(~globals, ~relation=Rows.relation(rows), ())] : []
        ),
      ),
    ]
    and rows_view =
        (~top, ~unreached=false, ~prev_broken, rows: list(Rows.t))
        : list(Node.t) => {
      let last =
        ListUtil.last_opt(rows) |> Option.map(~f=(r: Rows.t) => r.key);
      let (nodes, _, _) =
        List.fold_left(
          ~f=
            ((nodes, prev_broken, above), row: Rows.t) => {
              let status =
                switch (Rows.Status.of_row(row)) {
                | Pending when unreached => Rows.Status.Blocked
                | status => status
                };
              let node =
                view_row(
                  ~top,
                  ~unreached,
                  ~after_split=row.kind == End && after_split(above),
                  ~prev_broken,
                  ~above,
                  ~status,
                  ~only=List.length(rows) == 1,
                  ~is_last=last == Some(row.key),
                  row,
                );
              (nodes @ node, Rows.Status.broken_mark(status), Some(row));
            },
          ~init=([], prev_broken, None),
          rows,
        );
      nodes;
    }
    and view_row =
        (
          ~top,
          ~unreached,
          /* An end row under a step whose arms take its goal over: `≡ true`
           * and the stepper's controls. */
          ~after_split=false,
          ~prev_broken,
          /* The row drawn above this one in its chain. */
          ~above: option(Rows.t),
          ~status,
          ~only,
          ~is_last,
          row: Rows.t,
        )
        : list(Node.t) => {
      let relation = Rows.relation_to_above(above);
      let first_in_chain = Option.is_none(above);
      let relation_menu: option(RelationMenu.t) =
        switch (above) {
        | Some({kind: Step(_), entry: Some(entry), step, _}) =>
          Some({
            choices: Rows.choices(entry.asked),
            written: relation.written ? Some(relation.relation) : None,
            choose: r => edit_syntax(Picker.Patches.relate(step, r)),
          })
        | Some({kind: Step(_), entry: None, _})
        | Some({kind: Hole | End, _})
        | None => None
        };
      switch (row.kind) {
      /* With history off, only the rows where the proof continues show. */
      | Step(_) when !globals.settings.core.evaluation.stepper_history => []
      | Step(nested) =>
        let step = row.step;
        let missing =
          switch (Statics.Map.lookup(Proof.rep_id(step), info_map)) {
          | Some(info) =>
            List.find_map(
              ~f=
                fun
                | Mark.InexhaustiveMatch(_, _, example) => Some(example)
                | _ => None,
              Info.marks_of(info),
            )
          | None => None
          };
        let conditions = Rows.side_conditions(row);
        let expanded =
          switch (Model.find(row.key, model)) {
          | Some(local) => local.expanded
          | None => []
          };
        let toggle = i => inject((row.key, ToggleCondition(i)));
        let layout = Rows.layout(row, ~expanded);
        let is_open = i =>
          switch (layout) {
          | Block({conditions, _}) =>
            List.mem(conditions, i, ~equal=Int.equal)
          | Line => false
          };
        let dots =
          List.concat(
            List.mapi(
              ~f=
                (i, ob) =>
                  is_open(i) ? [] : [Condition.dot(~toggle=toggle(i), ob)],
              conditions,
            ),
          );
        let block =
          switch (layout) {
          | Line => None
          | Block({conditions: open_conditions, arms: has_arms}) =>
            Some(
              List.filter_map(
                ~f=
                  i =>
                    List.nth(conditions, i)
                    |> Option.map(~f=ob =>
                         Condition.view(
                           ~globals,
                           ~edit_syntax,
                           ~exits=checking(row) ? [] : exits(ob),
                           ~toggle=toggle(i),
                           ob,
                         )
                       ),
                open_conditions,
              )
              @ (has_arms ? arms(row, nested) : []),
            )
          };
        Row.view(
          ~globals,
          ~status,
          ~show_equiv=!first_in_chain && Model.find(row.key, model) != None,
          ~relation,
          ~relation_menu,
          ~after_broken=prev_broken != None,
          ~blocked_note=?unreached_note(unreached),
          ~checking=checking(row),
          ~delete=Some(edit_syntax(Picker.Patches.remove(step))),
          ~missing,
          ~repair=
            Row.repairs(
              ~settings=globals.settings.core,
              ~edit_syntax,
              ~goal=
                switch (Model.find(row.key, model)) {
                | Some({goal, checking: false, _}) => Some(goal)
                | Some({checking: true, _})
                | None => None
                },
              ~proof_map,
              status,
              step,
            ),
          ~editor_view=goal_view(~hints=false, ~prev_broken, row),
          ~justification=Node.text(justification(step)),
          ~dots,
          ~block,
          (),
        )
        @ (
          switch (Rows.continuation(row)) {
          | Some(rows) =>
            rows_view(
              ~top,
              ~unreached,
              ~prev_broken=Rows.Status.broken_mark(status),
              rows,
            )
          | None => []
          }
        );
      | Hole
      | End =>
        /* A `?` marks a hole written mid-proof, whose box writes between
         * rows. At the end, the box alone says the proof continues here. */
        let unknown =
          row.kind == Hole && !is_last
            ? [div_c("step-unknown", [Node.text("?")])] : [];
        /* A finished chain, or one after a broken step, has nothing to
         * write. */
        let box =
          switch (prev_broken, Model.find(row.key, model)) {
          | (None, Some({box: Some(box), goal, _}))
              when row.continues && !ProofCheck.is_true(row.goal) =>
            Some((box, goal))
          | _ => None
          };
        /* What Enter would write, previewed on the line above the box. A
         * row with no box previews nothing, so a check doesn't put a
         * lozenge, and the room it takes, under a chain's `true`. */
        let lozenge = (clss, text) => [
          div_c("write-preview " ++ clss, [Node.text(text)]),
        ];
        let preview =
          switch (box, Model.find(row.key, model)) {
          | (None, _) => []
          | (Some(_), Some({checking: true, _})) =>
            lozenge("checking", "checking…")
          | (Some((box, _)), _) when Box.current(~tabs, box) == Write =>
            switch (Box.verdict(box)) {
            | Some(Found([_, ..._] as steps)) =>
              lozenge(
                "",
                String.concat(
                  ~sep=" · ",
                  List.map(~f=justification, steps),
                ),
              )
            | Some(Searching) => lozenge("searching", "searching…")
            /* The box's hint says nothing proves the step. */
            | Some(NotFound)
            | Some(Found([]))
            | None => []
            }
          | _ => []
          };
        let justification =
          div_c(
            "missing-step-justification",
            unknown
            @ preview
            @ [
              Node.div(
                ~attrs=[Attr.classes(["stepper-controls"])],
                controls(~top),
              ),
            ],
          );
        /* Splices the written `?`, and its `;`, out of the proof. A hole
         * that is the whole chain is left alone. */
        let delete =
          row.kind == Hole && !only
            ? Some(edit_syntax(Picker.Patches.remove(row.step))) : None;
        let hints =
          switch (box) {
          | Some((box, _)) =>
            Box.current(~tabs, box) == Step && !checking(row)
          | None => false
          };
        let unproven = Rows.is_unproven(~proof_map, row);
        /* With part of the goal selected, the box writes its
         * replacement. */
        let replacing =
          switch (box) {
          | Some((box, goal)) when Box.current(~tabs, box) == Write =>
            Update.selected_part(goal) == None ? None : Box.columns(goal)
          | _ => None
          };
        /* Whether to mark where the highlighted use of a rule would act. */
        let previewing =
          switch (box) {
          | Some((box, _)) => Box.current(~tabs, box) == Write
          | None => false
          };
        let box =
          switch (box) {
          | Some((box, goal)) => [
              Box.view(
                ~globals,
                ~key=row.key,
                ~tabs,
                ~inject=a => inject((row.key, a)),
                ~write=write(row),
                ~write_steps=write_steps(row),
                ~take_focus=take_focus(Box(row.key)),
                ~focused=focused(Box(row.key)),
                ~escape=
                  Ui_effect.Many([
                    take_focus(Goal(row.key)),
                    Ui_effect.of_sync_fun(
                      () => Haz3lcore.FocusEffect.schedule_cell(),
                      (),
                    ),
                  ]),
                ~replacing,
                ~offered=Rows.offered(~above=relation, goal.asked),
                box,
                goal,
              ),
            ]
          | None => []
          };
        switch (prev_broken, Model.find(row.key, model)) {
        | _ when after_split => [Row.reached_true(~globals), justification]
        | (Some(_), _)
        | (None, Some(_)) =>
          Row.view(
            ~globals,
            ~status,
            ~show_equiv=!first_in_chain,
            ~relation,
            ~relation_menu,
            ~after_broken=prev_broken != None,
            ~blocked_note=?unreached_note(unreached),
            ~pending=unproven,
            ~checking=checking(row),
            ~delete,
            ~editor_view=
              goal_view(
                ~hints,
                ~previewing,
                ~into_box=replacing != None,
                ~prev_broken,
                row,
              ),
            ~justification,
            (),
          )
          @ box
        | (None, None) => [justification]
        };
      };
    }
    /* The goals a step creates, as dark arms: a bar over a slot holding
     * the arm's own stepper. The bar is a sentence opening with the step's
     * keyword, as on its lozenge: every part of it written in the proof
     * text is an editor onto that text, and every part the checker derives
     * (a type, a default name, a case's facts) is printed code. */
    and arms = (row: Rows.t, nested: Rows.nested): list(Node.t) => {
      let step = row.step;
      let arm = (bar, slot) => [
        div_c("step-arm-bar", bar),
        div_c("step-slot", slot),
      ];
      let dark = sections => [div_c("step-section arm", sections)];
      /* The step's `i`-th child in the proof text, edited in place. */
      let editor = (~slot=Focus.Arg, i, fallback) =>
        splice(
          ~step,
          ~slot,
          ~target=SubEditor.Target.child(~anchor=Proof.rep_id(step), i),
          fallback,
        );
      /* `assume`'s fact: its proposition, then its name. The named form
       * puts the name first in the text, at child 0. */
      let named_fact = (prop: Exp.t, name: HypPat.t) => [
        editor(1, Exp(prop)),
        bar_word("as"),
        editor(~slot=Name, 0, HypPat(name)),
      ];
      switch (nested, step.term) {
      | (Body(rows), Forall(p, _)) =>
        dark(
          arm(
            [bar_keyword("forall"), editor(0, Pat(p))]
            @ typed_var(p, rows),
            chain(rows),
          ),
        )
      | (Body(rows), Assume(e, name, _)) =>
        dark(
          arm([bar_keyword("assume")] @ named_fact(e, name), chain(rows)),
        )
      | (Body(rows), Revert(e, inst, _)) =>
        let with_ =
          switch (inst) {
          | Some((var, value)) => [
              bar_word("with"),
              editor(1, Exp(var)),
              bar_word("="),
              editor(2, Exp(value)),
            ]
          | None => []
          };
        dark(
          arm(
            [bar_keyword("revert"), editor(0, Exp(e))]
            @ with_
            @ [bar_word("into the goal as a premise")],
            chain(rows),
          ),
        );
      | (Body(rows), Generalize(e, _)) =>
        dark(
          arm(
            [
              bar_keyword("generalize"),
              editor(0, Exp(e)),
              bar_word("back into a forall"),
            ],
            chain(rows),
          ),
        )
      /* A `have` keeps its goal, so the goal above the block shows again
       * below it. The block says why: its top bar what is shown first, and
       * its foot, closing the block, the fact the goal below is proved
       * with. The proposition is edited in the top bar, the name in the
       * foot. */
      | (Premises({sub, _}), Have(e, name, _, _)) =>
        let prop = editor(1, Exp(e));
        let name = editor(~slot=Name, 0, HypPat(name));
        dark(
          arm([bar_keyword("first show"), prop], chain(sub))
          @ [
            div_c(
              "step-arm-bar step-arm-foot",
              [
                bar_keyword("then, assuming"),
                name,
                bar_word(":"),
                derived(Exp(e)),
                bar_punct(","),
                bar_word("continue:"),
              ],
            ),
          ],
        );
      | (Cases(case_rows), Cases(scrut, cases)) =>
        split(~keyword="cases", ~typed=true, row, scrut, cases, case_rows)
      | (Cases(case_rows), Induction(scrut, cases)) =>
        split(
          ~keyword="induction",
          ~typed=false,
          row,
          scrut,
          cases,
          case_rows,
        )
      /* Not an arm: the part the goal above underlines, rewritten in a box
       * an arrow runs to from that part, as the write box's does. */
      | (Focus(rows), Focus(_)) => focus_box(row, rows)
      | (Leaf | Body(_) | Cases(_) | Premises(_) | Focus(_), _) => []
      };
    }
    /* A focus's steps, in a box an arrow runs to from the part they
     * rewrite. Its range is a selection in the goal, so the box has no
     * bar to edit it in. */
    and focus_box = (row: Rows.t, rows: list(Rows.t)): list(Node.t) => {
      let part =
        Model.find(row.key, model)
        |> Option.bind(~f=(local: Model.local) =>
             ListUtil.hd_opt(local.deco.acts_on)
           );
      let col = c => float_of_int(c) *. globals.font_metrics.col_width;
      let (start, shift) =
        switch (part) {
        | Some({origin, last}) =>
          let last = last.row == origin.row ? last.col : origin.col + 1;
          ((col(origin.col) +. col(last)) /. 2., col(last) +. 10.);
        | None => (col(1), col(3))
        };
      [
        div_c(
          "step-focus",
          [
            curved_arrow(~start, ~end_=shift),
            Node.div(
              ~attrs=[
                Attr.classes(["step-focus-box"]),
                Attr.create(
                  "style",
                  sprintf("--shift: %.1fpx", shift +. 4.),
                ),
              ],
              chain(~target=false, rows),
            ),
          ],
        ),
      ];
    }
    and split =
        (~keyword, ~typed, row: Rows.t, scrut: Exp.t, cases, case_rows) => {
      let step = row.step;
      let anchor = Proof.rep_id(step);
      let set_cases = cases =>
        switch (Picker.Patches.set_cases(step, cases)) {
        | Some(patch) => edit_syntax(patch)
        | None => Ui_effect.Ignore
        };
      /* The facts a case adds to the split's scope: the case equation or
       * the inductive hypotheses. */
      let outer_facts =
        Rows.ctx(row)
        |> Option.map(~f=SemanticCtx.facts)
        |> Option.value(~default=[])
        |> List.map(~f=((_, id, _)) => id);
      let hypotheses = (rows: list(Rows.t)) =>
        switch (rows) {
        | [first, ..._] =>
          Rows.ctx(first)
          |> Option.map(~f=SemanticCtx.facts)
          |> Option.value(~default=[])
          |> List.filter(~f=((_, id, _)) =>
               !List.mem(outer_facts, id, ~equal=Id.equal)
             )
          |> List.rev_map(~f=((name, _, fact)) =>
               [
                 derived_name(name),
                 bar_word(":"),
                 derived(
                   Exp(
                     ProofRule.conclusion_exp(ProofRule.exp_to_rule(fact)),
                   ),
                 ),
               ]
             )
        | [] => []
        };
      /* `(where ih_t : …, ih_u : …)`, or nothing for a case that adds no
       * fact. */
      let where_ = (rows: list(Rows.t)) =>
        switch (hypotheses(rows)) {
        | [] => []
        | facts => [
            div_c(
              "step-arm-where",
              [bar_word("(where")]
              @ List.concat(
                  List.mapi(
                    ~f=
                      (i, fact) =>
                        i == 0 ? fact : [bar_punct(","), ...fact],
                    facts,
                  ),
                )
              @ [bar_punct(")")],
            ),
          ]
        };
      let case = (i, (pat: Pat.t, rows)) => {
        let remove_case =
          Widgets.button(
            Icons.trash,
            _ =>
              switch (ListUtil.remove_nth(i, cases)) {
              | Some(cases) => set_cases(cases)
              | None => Ui_effect.Ignore
              },
            ~tooltip="Remove case",
            ~clss=["subtle-button"],
          );
        let pattern =
          splice(
            ~step,
            ~slot=Pattern(i),
            ~target=
              SubEditor.Target.(
                child(~anchor, 0)
                |> descend(NthTile(["|", "=>"], i), ~child=0)
              ),
            Pat(pat),
          );
        /* A refused arm says why on a lozenge at the end of its bar, as a
         * broken step does on its line. Its steps have no goal to act on,
         * so they show as waiting. */
        let refused = Rows.refused_binding(row, pat);
        let unreached = refused != None;
        let (note, lozenge) =
          switch (refused) {
          | Some(var) => (
              [],
              [
                Row.lozenge(
                  ~popup=
                    ProofMarkView.message(
                      ~globals,
                      BinderCaptures({var: var}),
                    ),
                  Node.text("case"),
                ),
              ],
            )
          | None => (where_(rows), [])
          };
        [
          div_c(
            "step-arm-bar",
            [bar_keyword("case"), pattern] @ note @ [remove_case] @ lozenge,
          ),
          div_c("step-slot", chain(~unreached, rows)),
        ];
      };
      /* Any split can take another case. While cases are missing the
       * button shows without a hover, as what to do next. */
      let missing = cases_missing(row);
      let add_case =
        Picker.Patches.add_case(step)
        |> Option.map(~f=patch =>
             Widgets.button(
               Node.text("Case ..."),
               ~tooltip="Add case",
               ~clss=
                 ["subtle-button", "add-case-button"]
                 @ (missing ? ["missing"] : []),
               _ =>
               edit_syntax(patch)
             )
           )
        |> Option.to_list;
      /* The scrutinee is edited in place, in the bar that opens the C. */
      let scrut_bar =
        div_c(
          "step-arm-bar",
          [
            bar_keyword(keyword),
            bar_word("on"),
            splice(
              ~step,
              ~slot=Scrut,
              ~target=
                SubEditor.Target.(
                  child(~anchor, 0)
                  |> until(BeforeOrEnd(NthTile(["|", "=>"], 0)))
                ),
              Exp(scrut),
            ),
          ]
          @ (typed ? typed_of(Exp.rep_id(scrut)) : []),
        );
      [
        Node.div(
          ~attrs=[Attr.classes(split_classes(row))],
          [scrut_bar]
          @ List.concat(List.mapi(~f=case, case_rows))
          @ add_case,
        ),
      ];
    };
    let settings_modal =
      is_toplevel && globals.settings.core.evaluation.show_settings
        ? SettingsModal.view(
            ~inject=u => globals.inject_global(Set(u)),
            globals.settings.core.evaluation,
          )
        : [];
    settings_modal @ chain(~top=true, Rows.chain(~proof_map, proof));
  };
};
