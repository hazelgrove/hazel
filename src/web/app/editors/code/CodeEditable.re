/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Js_of_ocaml;
open Haz3lcore;
open Virtual_dom.Vdom;

/* pending insist press: (indicated target, gesture) of the last dead
   press that had a remedied move available, with its arm time — the
   confirmation window expires (a press minutes later must re-shake,
   not fire a forgotten convoy; also keeps demo cadence legible) */
let insist_pending:
  ref(option(((option(Haz3lcore.Id.t), Action.Gesture.t), float))) =
  ref(None);
let insist_window_ms = 1100.;
let insist_now = (): float => Js.to_float(Js.Unsafe.js_expr("Date.now()"));
let insist_armed = signature =>
  switch (insist_pending^) {
  | Some((s, t)) =>
    Poly.equal(s, signature) && Float.(insist_now() -. t < insist_window_ms)
  | None => false
  };
open Util;
open Poly;

/* A selectable editable code container component with statics and type-directed code completion. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = CodeWithStatics.Model;

module Update = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Perform(Action.t)
    | TAB
    | ContextMenu(ContextMenu.Model.action)
    | DebugConsole(string);

  exception CantReset;

  /* Setting, changing or clearing a pin is an undo step, whichever action
   * did it. Other focus moves stay out of history, as Action.is_historic
   * says: this deliberately overrides it for SampleFocus. */
  let pin_step =
      (before: Model.t, u: Updated.t(Model.t)): Updated.t(Model.t) => {
    let pin = (m: Model.t) => {
      let f = m.editor.state.zipper.refractors.sample_focus;
      (f.pinned_stack, f.pinned_span);
    };
    let (stack_b, span_b) = pin(before);
    let (stack_a, span_a) = pin(u.model);
    let changed =
      !Option.equal(Language.CallStack.equal, stack_a, stack_b)
      || !Option.equal(Language.Sample.equal_span_ref, span_a, span_b);
    {
      ...u,
      historic: u.historic || changed,
    };
  };

  /* A SetModel is an undo step only if undo would visibly restore
   * something. Probe actions that change only global settings (held
   * outside the undo snapshot) or a repaint counter return a model that
   * is the same for history. */
  let model_step =
      (action: Action.t, before: Model.t, u: Updated.t(Model.t))
      : Updated.t(Model.t) =>
    switch (action) {
    | Project(SetModel(idx, kind, new_model)) =>
      let old_model =
        ProjectorPerform.model_at(
          ~projector_list=before.editor.syntax.projector_list,
          ~projectors=before.editor.syntax.projectors,
          before.editor.state.zipper,
          kind,
          idx,
        );
      switch (old_model) {
      | Some(old_model)
          when ProjectorInit.same_for_history(kind, old_model, new_model) => {
          ...u,
          historic: false,
        }
      | Some(_)
      | None => u
      };
    | Project(
        SetSyntax(_) | SetIndicated(_) | RemoveIndicated | Focus(_) |
        SampleFocus(_) |
        Escape(_) |
        EscapeToLineEnd(_) |
        NewlineInString |
        JoinTextLines(_),
      )
    | Reparse
    | Buffer(_)
    | Paste(_)
    | Copy
    | Cut
    | Move(_)
    | Select(_)
    | Unselect(_)
    | Destruct(_)
    | Insert(_)
    | Put_down
    | ApplyCompletion(_)
    | Introduce
    | Probe(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | Refactor(_)
    | RefactorGesture(_)
    | RefactorPath(_)
    | Structural(_) => u
    };

  let update =
      (~settings: Settings.t, action: t, model: Model.t): Updated.t(Model.t) => {
    let perform = (action: Action.t, model: Model.t) =>
      switch (
        PerfMetrics.time_perform(~action, () =>
          Editor.Update.update(
            ~settings=settings.core,
            action,
            model.statics,
            model.dynamics,
            model.editor,
          )
        )
      ) {
      | Error(Action.Failure.Cant_refactor) =>
        /* dead press: gated-not-fall-through is the rule, but
           silence read as breakage — make the refusal visible.
           The model is UNCHANGED: quiet return, or every dead press
           eats an undo frame (andrew) */
        CodeFlip.shake_dead_press(
          ~segment=model.editor.syntax.segment,
          ~axis=
            switch (action) {
            | RefactorGesture(Up | Down) => `Y
            | _ => `X
            },
          (),
        );
        Updated.return_quiet(model);
      | Error(err) => raise(Action.Failure.Exception(err))
      | Ok(editor) =>
        Model.{
          editor,
          statics: model.statics,
          dynamics: model.dynamics,
          context_menu: None,
        }
        |> Updated.return(
             ~historic=Action.is_historic(action),
             /* With probe_all on, a placed probe's samples already exist
              * (they show instantly), but ambient samples carry no env
              * (CachedStatics.compute_targets), so re-evaluate to give the
              * new probe its bindings. */
             ~is_edit=Action.is_edit(action),
             ~recalculate=true,
             ~scroll={
               switch (action) {
               | Move(Point(_)) => Updated.Never
               | Select(All) => Never
               | Select(Resize(Point(_))) => Never
               | Move(_)
               | Select(_)
               | Destruct(_)
               | Insert(_)
               | Put_down
               | Buffer(Set(_) | Accept | Clear)
               | Paste(_)
               | Copy
               | Cut
               | Reparse
               | Introduce
               | Refactor(_)
               | RefactorGesture(_)
               | RefactorPath(_)
               | Probe(StepInto(_))
               | Format(_)
               | AdjustIndent(_, _)
               | ApplyCompletion(_)
               | ToggleLineComment
               /* These change the layout and move the caret */
               | Project(NewlineInString | JoinTextLines(_)) => Always
               | Project(
                   SampleFocus(_) | SetIndicated(_) | RemoveIndicated |
                   SetSyntax(_) |
                   SetModel(_) |
                   Focus(_) |
                   Escape(_) |
                   EscapeToLineEnd(_),
                 )
               | Unselect(_)
               | Structural(_)
               | Probe(_) => Never
               };
             },
           )
        |> pin_step(model)
        |> model_step(action, model)
      };
    switch (action) {
    | Perform(action) =>
      /* INSIST: a dead gesture press with a remedied move available
         (convoy hoist / lift-to-helper) shakes; the SAME press again
         fires the remedy. Transient interaction state, deliberately
         imperative (not model): it never affects the document and
         must not survive undo/replay. */
      let action =
        switch (action) {
        | RefactorGesture(g) =>
          let z = model.editor.state.zipper;
          let info_map = model.statics.info_map;
          let term = model.statics.term;
          let signature = (Haz3lcore.Indicated.index(z), g);
          switch (Refactor.gesture(~info_map, ~term, g, z)) {
          | Some(_) =>
            /* a plain rung mid-journey keeps carrying mode armed
               (and refreshes its window): one shake per (grab,
               direction) journey, not one per convoy step */
            if (insist_armed(signature)) {
              insist_pending := Some((signature, insist_now()));
            } else {
              insist_pending := None;
            };
            action;
          | None =>
            switch (Refactor.gesture_insist(~info_map, ~term, g, z)) {
            | Some(kind) =>
              if (insist_armed(signature)) {
                insist_pending := Some((signature, insist_now()));
                Action.Refactor(kind);
              } else {
                insist_pending := Some((signature, insist_now()));
                CodeFlip.shake_insist();
                action;
              }
            | None =>
              /* refused outright: the grabbed form's delimiters go
                 red (press registered, no-go — distinguishes a wall
                 from a mis-hit chord), plus the culprit tokens when
                 the refusal has nameable ones (andrew). The insist
                 prompt stays a PLAIN shake: red = refused, plain =
                 press again, silence = only for non-gesture keys. */
              let culprits = Refactor.gesture_blockers(~term, g, z);
              let grab =
                switch (Haz3lcore.Indicated.index(z)) {
                | Some(t) => [t]
                | None => []
                };
              switch (culprits @ grab) {
              | [] => ()
              | ids => CodeFlip.request_shake(ids)
              };
              insist_pending := None;
              action;
            }
          };
        | _ =>
          /* any actual edit invalidates an armed insist (the program
             the shake described no longer exists); caret motion and
             selection keep it (andrew: come-back-and-continue is fine,
             edits should reset) */
          if (Action.is_edit(action)) {
            insist_pending := None;
          };
          action;
        };
      if (settings.core.flip_animations && Action.should_animate(action)) {
        /* Rapid input snaps instead of gliding: every qualifying action
           starts a fresh 125ms caret translate, so under key repeat the
           caret is perpetually mid-glide, visibly trailing the text.
           Animate only when the previous glide has had time to finish —
           discrete jumps keep the animation, bursts stay tight.
           The indication backing FLIPs by id like the caret; ids only
           survive the action when the same construct stays indicated
           (focus-follows-content), which is exactly when motion makes
           sense — otherwise the request drops out harmlessly */
        if (Animation.caret_glide_available()) {
          Animation.request(
            [Animation.Actions.move("caret")]
            @ (
              JsUtil.ids_with_prefix("indication-")
              @ JsUtil.ids_with_prefix("varhl-")
              @ JsUtil.ids_with_prefix("errdec-")
              @ JsUtil.ids_with_prefix("warndec-")
              |> List.map(~f=Animation.Actions.move)
            ),
          );
        };
        switch (action) {
        | Refactor(_)
        | RefactorGesture(_)
        | RefactorPath(_) =>
          /* feed's clone flies from the def it splits off (D2
             emergeMode=clone) — stage the source ids for the flight
             pairing; non-feed kinds stage [] (no-op) */
          {
            let z = model.editor.state.zipper;
            let info_map = model.statics.info_map;
            let term = model.statics.term;
            CodeFlip.set_emerge_src(
              switch (action) {
              | RefactorGesture(g) =>
                Refactor.gesture_emerge_source(~info_map, ~term, g, z)
              | Refactor(kind) =>
                Refactor.refactor_emerge_source(~info_map, ~term, kind, z)
              /* one step: its own source; a run (several feeds) has
                 no unique pairing */
              | RefactorPath([(kind, target)]) =>
                Refactor.path_emerge_source(~info_map, ~term, kind, target)
              | _ => []
              },
            );
            CodeFlip.set_merge(
              switch (action) {
              | RefactorGesture(g) =>
                Refactor.gesture_merge_target(~info_map, ~term, g, z)
              | Refactor(kind) =>
                Refactor.refactor_merge_target(~info_map, ~term, kind, z)
              | RefactorPath([(kind, target)]) =>
                Refactor.path_merge_target(~info_map, ~term, kind, target)
              | _ => ([], [])
              },
            );
          };
          CodeFlip.request(model.editor.syntax);
        | _ when settings.core.animate_all_edits && Action.is_edit(action) =>
          /* movement only: grow-ins on every keystroke/completion
             re-animate constantly and read as churn */
          CodeFlip.request(~enters=false, model.editor.syntax)
        | _ => ()
        };
      };
      perform(action, model);
    | DebugConsole(key) =>
      DebugConsole.print(~settings, model, key);
      model |> Updated.return_quiet;
    | ContextMenu(action) =>
      let new_state =
        ContextMenu.WithContext.update(
          ~info_map=model.statics.info_map,
          ~elaborated=model.statics.elaborated,
          ~zipper=model.editor.state.zipper,
          action,
          model.context_menu,
        );
      {
        ...model,
        context_menu: new_state,
      }
      |> Updated.return_quiet;
    | TAB =>
      /* Attempt to act intelligently when TAB is pressed.
       * TODO: Consider more advanced TAB logic. Instead
       * of simply moving to next hole, if shards are missing
       * but can't immediately put down, move to next position of
       * interest, which is closet of: nearest position where can
       * put down, farthest position where can put down, next hole */
      let z = model.editor.state.zipper;
      let action: Action.t =
        Selection.is_buffer(z.selection)
          ? Buffer(Accept)
          : (
            /* caret pinned to a quiver chip: Tab dispatches that
               obligation (CompletionQuery.tab_action — the same list
               the quiver draws at the caret), whether or not an inline
               buffer is showing (buffers only appear on edits; the
               chip is always live) */
            switch (CompletionQuery.tab_action(z)) {
            | Some(a) => a
            | None =>
              Zipper.can_put_down(z)
                ? Put_down : Move(Goal(NextProblem(Right)))
            }
          );
      perform(action, model);
    };
  };

  let calculate = CodeWithStatics.Update.calculate;
};

module Selection = {
  open Cursor;

  // Editor selection is handled within Editor.t
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = unit;

  let is_command_palette_open = (): bool => {
    let palette = JsUtil.get_elem_by_id("ninja-keys");
    Js.Unsafe.get(palette, "opened");
  };

  let get_cursor_info =
      (
        ~inject: Update.t => Ui_effect.t(unit),
        ~selection as (),
        model: Model.t,
      )
      : cursor(Update.t) => {
    let of_shortcut = ContextualAction.of_shortcut;
    let action = a => inject(Perform(a));
    {
      ...
        CodeWithStatics.Model.get_cursor_info(model)
        |> map(x => Update.Perform(x)),
      editor_read_only: false,
      implied_hole:
        Lazy.from_fun(() =>
          ImpliedHole.at_caret(
            ~statics=model.statics,
            model.editor.state.zipper,
          )
        ),
    }
    |> Cursor.with_lazy_actions(() =>
         Haz3lcore.Refactor.menu_items(
           ~info_map=model.statics.info_map,
           ~term=model.statics.term,
           model.editor.state.zipper,
         )
         |> List.map(~f=((kind, label, _tooltip)) =>
              ContextualAction.of_dynamic(
                ~action=inject(Perform(Refactor(kind))),
                ~section=Refactoring,
                ~mdIcon="compress",
                label,
              )
            )
       )
    |> Cursor.with_actions([
         /* Navigation */
         of_shortcut(
           ~action=action(Move(Goal(BindingSiteOfIndicatedVar))),
           GoToDefinition,
         ),
         of_shortcut(
           ~action=action(Move(Goal(NextProblem(Left)))),
           GoToPreviousProblem,
         ),
         of_shortcut(
           ~action=action(Move(Goal(NextProblem(Right)))),
           GoToNextProblem,
         ),
         /* Selection */
         of_shortcut(
           ~action=action(Select(Term(Current))),
           SelectCurrentTerm,
         ),
         of_shortcut(~action=action(Select(All)), SelectAll),
         of_shortcut(
           ~action=action(Select(ToggleFocus)),
           ToggleSelectionFocus,
         ),
         of_shortcut(
           ~action=action(Select(SetFocus(Left))),
           SetSelectionFocusLeft,
         ),
         of_shortcut(
           ~action=action(Select(SetFocus(Right))),
           SetSelectionFocusRight,
         ),
         of_shortcut(
           ~action=action(Select(Resize(Local(Left, ByToken)))),
           ExtendSelectionLeftByToken,
         ),
         of_shortcut(
           ~action=action(Select(Resize(Local(Right, ByToken)))),
           ExtendSelectionRightByToken,
         ),
         /* Projection */
         of_shortcut(
           ~action=action(Project(SetIndicated(Specific(Fold)))),
           Fold,
         ),
         of_shortcut(~action=action(Probe(ToggleManual)), Probe),
         of_shortcut(~action=action(Probe(ToggleStatics)), Statics),
         of_shortcut(
           ~action=action(Project(SetIndicated(ChooseLivelit))),
           Livelit,
         ),
         /* Editor tools */
         of_shortcut(~action=action(Buffer(Set(TyDi))), TydiAssistant),
         of_shortcut(
           ~action=inject(Perform(Reparse)),
           ReparseCurrentEditor,
         ),
         of_shortcut(~action=action(Introduce), Introduce),
         of_shortcut(~action=action(Format(Indent)), ReIndent),
         of_shortcut(~action=action(Format(Spacing)), NormalizeSpacing),
         of_shortcut(~action=action(Format(Pretty)), PrettyPrint),
       ]);
  };

  /* Focus the indicated probe (if any) */
  let focus_indicated_probe = (model: Model.t): option(Update.t) => {
    let z = model.editor.state.zipper;
    let refractors =
      z.refractors.manuals @ Id.Map.to_alist(z.refractors.multis.ephemerals);
    Indicated.index(z)
    |> Option.bind(~f=id =>
         List.findi(refractors, ~f=(_, (rid, _)) => rid == id)
       )
    |> Option.map(~f=((idx, _)) =>
         Update.Perform(Project(Focus(idx, Probe, None)))
       );
  };

  /* Focus a probe on the current line (for end-of-line bounce) */
  let focus_probe_on_row = (model: Model.t): option(Update.t) => {
    let z = model.editor.state.zipper;
    let measured = model.editor.syntax.measured;
    let caret_row = Zipper.Caret.point(measured, z).row;
    let refractors =
      z.refractors.manuals @ Id.Map.to_alist(z.refractors.multis.ephemerals);
    List.findi(refractors, ~f=(_, (id, _)) =>
      Measured.find_by_id(id, measured)
      |> Option.exists(~f=(m: Measured.measurement) =>
           m.last.row == caret_row
         )
    )
    |> Option.map(~f=((idx, _)) =>
         Update.Perform(Project(Focus(idx, Probe, None)))
       );
  };

  let handle_key_event =
      (~selection as (), model: Model.t): (Key.t => option(Update.t)) =>
    fun
    | { key: D("Escape"), _ } when is_command_palette_open() =>
      /* Let Escape bubble so NinjaKeys can close itself. */
      None
    | { key: D("Tab"), sys: _, shift: Up, meta: Up, ctrl: Up, alt: Up, _ } =>
      Some(Update.TAB)
    | { key: D("Enter"), meta: Up, ctrl: Up, alt: Up, _ }
        when ProjectorPerform.can_newline_in_string(model.editor.state.zipper) =>
      Some(Update.Perform(Project(NewlineInString)))
    /* Cmd+Enter (Mac) / Ctrl+Enter (PC) focuses indicated probe */
    | {
        key: D("Enter"),
        sys: Mac,
        shift: Up,
        meta: Down,
        ctrl: Up,
        alt: Up,
        _,
      }
    | {
        key: D("Enter"),
        sys: PC,
        shift: Up,
        meta: Up,
        ctrl: Down,
        alt: Up,
        _,
      } =>
      switch (focus_indicated_probe(model)) {
      | Some(_) as result => result
      | None => focus_probe_on_row(model)
      }
    /* Cmd+Right (Mac) / End (PC) at end of line: bounce into probe */
    | {
        key: D("ArrowRight"),
        sys: Mac,
        shift: Up,
        meta: Down,
        ctrl: Up,
        alt: Up,
        _,
      }
        when
          Zipper.linebreak_on(
            Right,
            Zipper.generalized_neighbors(model.editor.state.zipper),
          ) =>
      switch (focus_probe_on_row(model)) {
      | Some(_) as result => result
      | None => Some(Update.Perform(Move(Line(Right))))
      }
    | { key: D("End"), sys: PC, shift: Up, meta: Up, ctrl: Up, alt: Up, _ }
        when
          Zipper.linebreak_on(
            Right,
            Zipper.generalized_neighbors(model.editor.state.zipper),
          ) =>
      switch (focus_probe_on_row(model)) {
      | Some(_) as result => result
      | None => Some(Update.Perform(Move(Line(Right))))
      }
    /* Cmd+/ (Mac) / Ctrl+/ (PC) toggles line comment */
    | { key: D("/"), sys: Mac, shift: Up, meta: Down, ctrl: Up, alt: Up, _ }
    | { key: D("/"), sys: PC, shift: Up, meta: Up, ctrl: Down, alt: Up, _ } =>
      Some(Update.Perform(ToggleLineComment))
    /* Cmd+. (Mac) / Ctrl+. (PC) opens context menu - VS Code Quick Fix convention */
    | { key: D("."), sys: Mac, shift: Up, meta: Down, ctrl: Up, alt: Up, _ }
    | { key: D("."), sys: PC, shift: Up, meta: Up, ctrl: Down, alt: Up, _ } =>
      Some(Update.ContextMenu(ContextMenu.Model.Open))
    /* Shift+F10 opens context menu (VS Code convention) */
    | { key: D("F10"), sys: _, shift: Down, meta: Up, ctrl: Up, alt: Up, _ } =>
      Some(Update.ContextMenu(ContextMenu.Model.Open))
    | {
        key: D(key),
        sys: Mac | PC,
        shift: Down,
        meta: Up,
        ctrl: Up,
        alt: Up,
        _,
      }
        when Keyboard.is_f_key(key) =>
      Some(Update.DebugConsole(key))
    | k =>
      Keyboard.handle_key_event(k) |> Option.map(~f=x => Update.Perform(x));

  let handle_key_event = (~selection, model: Model.t, key: Key.t) =>
    /* Context menu key dispatch (Escape/ArrowUp/ArrowDown/Enter) is handled
     * at the document level by ContextMenuListener while the menu is open,
     * so it doesn't reach this handler. */
    switch (
      ProjectorView.key_handoff(
        model.editor,
        key,
        model.editor.syntax.projector_list,
      )
    ) {
    | Some(action) => Some(Update.Perform(Project(action)))
    | None => handle_key_event(~selection, model, key)
    };

  let jump_to_tile = (id: Id.t, model: Model.t): option(Update.t) => {
    TermData.root_piece(id, model.editor.syntax.term_data)
    |> Option.map(~f=_ => Update.Perform(Move(Goal(TileId(id)))));
  };
};

/* The incremental-evaluation overlay is the first of the editor's unkeyed
   overlay siblings. It is rendered even when it has nothing to show: if it
   came and went with evaluation progress, every sibling after it (including
   the projectors) would shift position on each edit, the vdom differ would
   rebuild their DOM, and a control being dragged (e.g. a slider's
   <input type=range>) would lose its pointer capture mid-drag. */
let incr_eval_overlay = (content: option(Node.t)): list(Node.t) => [
  Node.div(
    ~attrs=[Attr.classes(["code-deco", "incremental-deco"])],
    Option.to_list(content),
  ),
];

/* Decides whether the overlay has content (a prediction exists and the
   deco is shown or evaluation is pending); the slot is kept either way. */
let incr_eval_overlay_for =
    (~predicted_reuse: option('a), ~show: bool, content: 'a => Node.t)
    : list(Node.t) =>
  incr_eval_overlay(
    switch (predicted_reuse, show) {
    | (Some(predicted_reuse), true) => Some(content(predicted_reuse))
    | (Some(_), false)
    | (None, true)
    | (None, false) => None
    },
  );

module View = {
  type event =
    | MakeActive;

  let container_target = (current_target: Js.opt(Js.t(Dom_html.element))) =>
    current_target
    |> Js.Opt.get(_, _ => failwith(""))
    |> JsUtil.get_child_with_class(_, "code-container")
    |> OptUtil.get_or_raise(
         Invalid_argument("CodeEditable.View.container_target"),
       );

  module PointerCapture = {
    /* This uses the Pointer Capture API to keep mouse movement data flowing
     * to an editor even when the mouse exits the editor element or even
     * browser window. This is necessary to (for example) be able to select
     * upwards while auto-scrolling the editor by flinging your mouse to the
     * top of your screen; otherwise, the selection action stops as the
     * mouse exits the editor element's bounding box. */

    let set = (target, pointer_id) =>
      JsUtil.setPointerCapture(container_target(target), pointer_id);

    let release = (target, pointer_id) =>
      if (JsUtil.hasPointerCapture(container_target(target), pointer_id)) {
        JsUtil.releasePointerCapture(container_target(target), pointer_id);
      };
  };

  module MouseState = Pointer.MkState();

  /* Toggle an `is-resizing` class on the editor's code-container
   * for the duration of a drag gesture. Used by CSS to suppress
   * caret-tracking decorations (e.g. variable highlights) while the
   * selection is being actively manipulated — including the
   * zero-width frame when a drag crosses back through the anchor. */
  module DragClass = {
    let name = Js.string("is-resizing");
    let add = (target: Js.opt(Js.t(Dom_html.element))): unit =>
      try(container_target(target)##.classList##add(name)) {
      | _ => ()
      };
    let remove = (target: Js.opt(Js.t(Dom_html.element))): unit =>
      try(container_target(target)##.classList##remove(name)) {
      | _ => ()
      };
  };

  let deco =
      (
        ~expand_selection=false,
        ~syntax: CachedSyntax.t,
        ~info_map: Language.Statics.Map.t,
        ~globals: Globals.t,
        ~on_apply: option(Id.t => Ui_effect.t(unit))=None,
        z: Zipper.t,
      ) => {
    /* one flatten + one completion shared by every completion-aware
       decoration; lazy so healthy-code renders with quiver off never
       pay them */
    let engine_seg =
      Lazy.from_fun(() => Zipper.unselect_and_zip(~erase_buffer=true, z));
    let completion =
      Lazy.from_fun(() =>
        CanonicalCompletion.for_editor(Lazy.force(engine_seg))
      );
    [
      CaretDec.view(
        ~measured=syntax.measured,
        ~font_metrics=globals.font_metrics,
        z,
      ),
      Arms.Indicated.term(
        ~refine_sort=
          (id, mold_out) =>
            Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out),
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.font_metrics,
        ~syntax,
        ~completion,
        z,
      ),
      (
        expand_selection
          ? Highlight.selection_expanded(~term_data=syntax.term_data)
          : Highlight.selection
      )(
        ~measured=syntax.measured,
        ~shape_map=syntax.shape_map,
        ~font_metrics=globals.font_metrics,
        z,
      ),
      Highlight.colors(
        ~font_metrics=globals.font_metrics,
        ~syntax,
        globals.color_highlights,
      ),
      VarHighlight.view(
        ~measured=syntax.measured,
        ~font_metrics=globals.font_metrics,
        ~info_map,
        z,
      ),
    ]
    @ (
      globals.settings.quiver
        ? [
          QuiverDec.view(
            ~flagpole=globals.settings.quiver_flagpole,
            ~head_padding=
              CompletionQuery.chip_at_caret(~seg=Lazy.force(engine_seg), z)
              |> Option.bind(_, ~f=(i: CanonicalCompletion.insertion) =>
                   List.hd(i.delimiters)
                 )
              |> Option.bind(_, ~f=(d: CanonicalCompletion.delimiter_info) =>
                   d.typed_len == None
                     ? Some(CompletionQuery.padding(z, d)) : None
                 ),
            ~measured=syntax.measured,
            ~font_metrics=globals.font_metrics,
            ~caret_pos={
              let p = Zipper.Caret.point(syntax.measured, z);
              Some((p.row, p.col));
            },
            ~caret_form=
              Some((CaretDec.side_of(z), Zipper.Caret.direction(z))),
            ~on_apply,
            ~droppable=
              z.caret == Outer
                ? Zipper.missing_shards_hd(z)
                  |> Option.map(~f=(t: Haz3lcore.Tile.t) =>
                       (t.id, Haz3lcore.Tile.l_shard(t))
                     )
                : None,
            /* the caret's chips — the same query Tab dispatches */
            ~owned=
              CompletionQuery.chips_at_caret(~seg=Lazy.force(engine_seg), z),
            Lazy.force(engine_seg),
          ),
        ]
        : []
    );
  };

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~edit_mode: EditMode.t(Update.t, unit),
        ~overlays: list(Node.t)=[],
        ~lines: bool=false,
        ~cull: bool=false,
        ~dynamics: Language.Dynamics.Map.t,
        ~predicted_reuse: option(Language.EvaluatorState.incr_eval)=?,
        ~pending_eval_ids: list(Id.t)=[],
        ~show_active_eval: bool=false,
        ~expand_selection=?,
        model: Model.t,
      ) => {
    let selected = EditMode.is_active(edit_mode);
    let inject =
      switch (edit_mode) {
      | ReadOnly => (_ => Ui_effect.Ignore)
      | Editable({ inject, _ }) => inject
      };
    let escape =
      switch (edit_mode) {
      | ReadOnly => (_ => Ui_effect.Ignore)
      | Editable({ escape, _ }) => escape
      };
    /* Editor-level clipboard helpers: Firefox won't dispatch native
       clipboard events to a focused non-editable element (the editor
       div has tabindex(0) but is not contenteditable). Shared by the
       keyboard shortcuts and the context menu. */
    let selection_has_refractors =
        (refractors: Haz3lcore.Zipper.Refractor.t, selection) =>
      if (List.is_empty(refractors.manuals)) {
        false;
      } else {
        let ids = Haz3lcore.Segment.ids(selection);
        List.exists(
          ~f=
            id =>
              List.exists(
                ~f=((id2, _)) => Id.equal(id, id2),
                refractors.manuals,
              ),
          ids,
        );
      };
    let copy_selection = () => {
      let z = model.editor.state.zipper;
      let segment = Printer.copied_segment(z);
      let full =
        Printer.of_segment(~refractors=z.refractors.manuals, segment);
      let str = Zipper.trim_selected_text(~printed=segment, z, full);
      /* Cache for paste reuse only when nothing was trimmed: a trimmed
         sub-token string must re-parse on paste, not round-trip to the
         full segment. */
      let cache_for_paste =
        String.equal(str, full)
        && !selection_has_refractors(z.refractors, segment)
          ? Effect.of_sync_fun(
              () => Haz3lcore.Parser.set_segment_cache(Some(segment), str),
              (),
            )
          : Effect.Ignore;
      Effect.Many([cache_for_paste, JsUtil.write_clipboard(str)]);
    };
    let paste_from_clipboard = () =>
      Effect.bind(JsUtil.read_clipboard(), ~f=text =>
        inject(
          Perform(
            Haz3lcore.Action.Paste(
              Parser.prepare_clipboard(model.editor.state.zipper, text),
            ),
          ),
        )
      );
    /* Inject for context-menu rows. Clipboard rows need view-layer side
       effects the core can't perform: Copy/Cut write the system clipboard
       before dispatch, and PasteFromClipboard starts an async read whose
       result is dispatched as the real Paste, closing the menu
       immediately. Both are Effects, so the clipboard is touched when the
       row fires rather than when its Effect is built. */
    let perform_from_menu = (c: ContextMenu.command): Ui_effect.t(unit) =>
      switch (c) {
      | Perform(Copy) =>
        Effect.Many([copy_selection(), inject(Perform(Copy))])
      | Perform(Cut) =>
        Effect.Many([copy_selection(), inject(Perform(Cut))])
      | PasteFromClipboard =>
        Effect.Many([
          paste_from_clipboard(),
          inject(ContextMenu(ContextMenu.Model.Close)),
        ])
      | Perform(a) => inject(Perform(a))
      };
    /* Sync document-level listeners (click-outside + keyboard) for the
     * context menu. Keys are dispatched at capture phase so the editor's
     * window-level handler doesn't see them while the menu is open. */
    ContextMenuListener.sync(
      ~menu_open=selected && Model.context_menu_is_open(model),
      ~on_close=() => inject(ContextMenu(ContextMenu.Model.Close)),
      ~handle_key=
        key_str =>
          ContextMenu.WithContext.handle_listener_key(
            ~info_map=model.statics.info_map,
            ~term=model.statics.term,
            ~elaborated=model.statics.elaborated,
            ~zipper=model.editor.state.zipper,
            ~dispatch_menu=a => inject(ContextMenu(a)),
            ~dispatch_action=perform_from_menu,
            model.context_menu,
            key_str,
          ),
      (),
    );
    if (selected) {
      CodeDrag.sync(
        ~settings=globals.settings.core,
        ~info_map=model.statics.info_map,
        ~term=model.statics.term,
        ~measured=model.editor.syntax.measured,
        ~segment=model.editor.syntax.segment,
        ~shape_map=model.editor.syntax.shape_map,
        ~font_metrics=globals.font_metrics,
        model.editor.state.zipper,
      );
    };
    let edit_decos =
      selected
        ? deco(
            ~expand_selection?,
            ~syntax=model.editor.syntax,
            ~info_map=model.statics.info_map,
            ~globals,
            ~on_apply=
              Some(id => inject(Perform(ApplyCompletion(One(id))))),
            model.editor.state.zipper,
          )
          @ [
            Arms.Refractors.all(
              ~font_metrics=globals.font_metrics,
              ~syntax=model.editor.syntax,
              ~completion=Arms.lazy_completion(model.editor.state.zipper),
              model.editor.state.zipper,
            ),
          ]
          @ (
            switch (model.context_menu) {
            | Some(_) => [
                /* Backdrop for scroll-close. Click handling is done via
                   ContextMenuListener's document-level event listener. */
                Node.div(
                  ~attrs=[
                    Attr.classes(["context-menu-backdrop"]),
                    Attr.on_wheel_js_of_ocaml(_ =>
                      inject(ContextMenu(ContextMenu.Model.Close))
                    ),
                  ],
                  [],
                ),
                ContextMenu.view(
                  ~inject=perform_from_menu,
                  ~inject_menu=a => inject(ContextMenu(a)),
                  ~syntax=model.editor.syntax,
                  ~info_map=model.statics.info_map,
                  ~term=model.statics.term,
                  ~elaborated=model.statics.elaborated,
                  ~font_metrics=globals.font_metrics,
                  ~model=model.context_menu,
                  model.editor.state.zipper,
                ),
              ]
            | None => []
            }
          )
        : [];
    let zipper = model.editor.state.zipper;
    /* never cull a cell that opted out (the range is measured on another
       cell), and cull only in auto-probe mode, else a stale range could hide
       manual probes */
    let visible =
      cull && globals.settings.autoprobe_mode != Haz3lcore.AutoProbe.Off
        ? globals.visible_rows : None;
    let refractor_data =
      RefractorView.mk_data(
        ~refractors=
          Id.Map.merge_skewed(
            zipper.refractors.manuals |> Id.Map.of_list,
            zipper.refractors.multis.ephemerals,
            ~combine=(~key as _, _, b) =>
            b
          ),
        ~syntax=model.editor.syntax,
        ~indicated=Indicated.for_decoration(zipper),
        ~statics=model.statics.info_map,
        ~dynamics,
        ~sample_focus=zipper.refractors.sample_focus,
        ~editor_active=selected,
        ~visible?,
        ~refractor_rows=model.editor.syntax.refractor_rows,
        (),
      );
    let refractors_model =
      RefractorView.all(
        x => inject(Perform(x)),
        signal(MakeActive),
        globals.font_metrics,
        ~core_settings=globals.settings.core,
        ~visible?,
        ~refractor_rows=model.editor.syntax.refractor_rows,
        refractor_data,
        List.map(~f=fst, zipper.refractors.manuals)
        @ List.map(
            ~f=fst,
            Id.Map.to_alist(zipper.refractors.multis.ephemerals),
          ),
      );
    let projectors =
      ProjectorView.all(
        x => inject(Perform(x)),
        signal(MakeActive),
        globals.font_metrics,
        ~core_settings=globals.settings.core,
        ~visible?,
        ProjectorView.Model.mk(
          ~syntax=model.editor.syntax,
          ~indicated=Indicated.for_decoration(zipper),
          ~statics=model.statics.info_map,
          ~dynamics,
          ~sample_focus=zipper.refractors.sample_focus,
          ~editor_active=selected,
          ~elaborated=Some(model.statics.elaborated),
          ~error_ids=model.statics.error_ids,
          ~warning_ids=model.statics.warning_ids,
        ),
        model.editor.syntax.projector_list,
      );
    ProjectorView.ViewCache.log_frame();
    /* The nut-menu setting paints ReusePass predictions (frozen tint). Pending
     * evaluation highlights are transient progress feedback, so keep them on
     * while the worker is running. */
    let incr_eval_deco =
      incr_eval_overlay_for(
        ~predicted_reuse,
        ~show=globals.settings.show_incremental_deco || pending_eval_ids != [],
        predicted_reuse =>
        Highlight.incr_eval(
          ~font_metrics=globals.font_metrics,
          ~syntax=model.editor.syntax,
          ~pending_eval_ids,
          ~show_active_eval,
          ~show_frozen=globals.settings.show_incremental_deco,
          predicted_reuse,
        )
      );
    let overlays =
      incr_eval_deco
      @ [Node.div(~attrs=[Attr.classes(["code-deco"])], edit_decos)]
      @ [Node.div(~attrs=[Attr.classes(["overlays"])], overlays)]
      @ projectors
      @ refractors_model;
    let code_view =
      CodeWithStatics.View.view(~globals, ~overlays, ~cull, model);

    let loc = (e: Pointer.Event.t) =>
      FontMetrics.get_goal(
        ~font_metrics=globals.font_metrics,
        container_target(e.current_target),
        e.loc,
      );

    /* Pointer modifier → optional chunkiness override for
     * Select(Resize(Point(...))). Alt on Mac / Ctrl on PC swaps to the
     * non-default chunkiness (BySmart ↔ ByChar) per the "Character-level
     * mouse" setting. None means "use the settings default". */
    let drag_chunkiness_override =
        (pointer: Pointer.Event.t): option(Action.chunkiness) => {
      let modifier_held =
        switch (pointer.sys) {
        | Mac => pointer.alt == Down
        | PC => pointer.ctrl == Down
        };
      modifier_held
        ? Some(Keyboard.mouse_modifier_chunk(globals.settings.core)) : None;
    };

    /* True when a click location falls within the measured extent of
       the current selection (approximated by its first/last pieces).
       Right-click uses this to keep the selection alive so the context
       menu's Cut/Copy can act on it. */
    let click_in_selection = (click: Point.t): bool => {
      let z = model.editor.state.zipper;
      switch (z.selection.content) {
      | [] => false
      | [first, ..._] as content =>
        let measured = model.editor.syntax.measured;
        switch (
          try(
            Some((
              Measured.find_p(first, measured),
              Measured.find_p(List.last_exn(content), measured),
            ))
          ) {
          | _ => None
          }
        ) {
        | None => false
        | Some((head, tail)) =>
          Point.compare(click, head.origin) >= 0
          && Point.compare(click, tail.last) <= 0
        };
      };
    };

    /* a refactor drag grabbed at the press: candidate tracks are
       enumerated by CodeDrag.sync once the caret lands there */
    let arm_drag = (~click, ~touch, mouse: Pointer.Event.t, pointer_id: int) =>
      CodeDrag.arm(
        /* the path to the rung reached, one undo step */
        ~commit=
          steps =>
            Bonsai.Effect.Expert.handle(
              ~on_exn=raise,
              inject(Perform(RefactorPath(steps))),
            ),
        ~focus=
          id =>
            Bonsai.Effect.Expert.handle(
              ~on_exn=raise,
              inject(Perform(Move(Goal(TileId(id))))),
            ),
        ~click,
        ~pointer_id,
        ~readout=touch,
        ~ladders=
          globals.settings.core.drag_chain
          != Language.CoreSettings.DragChain.Off,
        ~push=globals.settings.core.drag_push,
        ~show_labels=globals.settings.core.drag_labels,
        ~show_tracks=globals.settings.core.drag_tracks,
        ~text_box=container_target(mouse.current_target),
        ~client=(float_of_int(mouse.loc.col), float_of_int(mouse.loc.row)),
        ~goal=loc(mouse),
      );

    let move_or_select = (~touch, mouse: Pointer.Event.t, pointer_id: int) =>
      switch (mouse) {
      | _ when touch && CodeDrag.active() =>
        /* another finger while one holds a construct */
        Effect.Ignore
      | { button: Left, shift: Down, _ } =>
        /* Shift+click extends (or starts) a selection and arms a
         * drag-resize. Registered without click-counting so a
         * following plain click starts a fresh streak. */
        MouseState.pointerdown_no_count(loc(mouse));
        PointerCapture.set(mouse.current_target, pointer_id);
        DragClass.add(mouse.current_target);
        Effect.Many([
          signal(MakeActive),
          inject(
            Perform(
              Select(
                Resize(Point(loc(mouse), drag_chunkiness_override(mouse))),
              ),
            ),
          ),
        ]);
      | { button: Left, sys: PC, ctrl: Down, _ }
      | { button: Left, sys: Mac, meta: Down, _ } =>
        /* Cmd/Ctrl: a drag pulls the grabbed construct along candidate
           tracks; a click jumps to the binding site */
        arm_drag(
          ~touch=false,
          ~click=
            () =>
              Bonsai.Effect.Expert.handle(
                ~on_exn=raise,
                inject(Perform(Move(Goal(BindingSiteOfIndicatedVar)))),
              ),
          mouse,
          pointer_id,
        );
        Effect.Many([
          signal(MakeActive),
          inject(Perform(Move(Point(loc(mouse), None)))),
        ]);
      | { button: Right, ctrl, _ } when ctrl != Down =>
        /* Right-click inside the selection keeps it (so the menu's
           Cut/Copy apply to it); outside, move the caret to the click
           location as a plain click would before opening the menu.
           Prevent_default also skips the browser's focus-on-press, so
           focus the editor here: keys after the menu belong to it. */
        Effect.Many(
          [
            Effect.Prevent_default,
            signal(MakeActive),
            Effect.of_sync_fun(
              () =>
                Js.Opt.iter(
                  mouse.current_target,
                  Haz3lcore.FocusEffect.focus_no_scroll,
                ),
              (),
            ),
          ]
          @ (
            click_in_selection(loc(mouse))
              ? [] : [inject(Perform(Move(Point(loc(mouse), None))))]
          )
          @ [inject(ContextMenu(ContextMenu.Model.Toggle))],
        )
      | { button: Left, _ } =>
        MouseState.pointerdown(loc(mouse));
        DragClass.add(mouse.current_target);
        let click_count = MouseState.count();
        /* Check how many clicks have happened recently
         * and cycle between options on-click */
        switch (click_count mod 3 + 1) {
        | 1 =>
          /* prepare to drag if the mouse moves */
          PointerCapture.set(mouse.current_target, pointer_id);
          if (touch) {
            /* touch has no Cmd: a finger held still picks up instead;
               the re-sent Move renders, which is when CodeDrag.sync
               enumerates the tracks */
            CodeDrag.hold(
              ~pointer_id,
              ~client=(
                float_of_int(mouse.loc.col),
                float_of_int(mouse.loc.row),
              ),
              () => {
                arm_drag(~click=() => (), ~touch=true, mouse, pointer_id);
                Bonsai.Effect.Expert.handle(
                  ~on_exn=raise,
                  inject(Perform(Move(Point(loc(mouse), None)))),
                );
              },
            );
          };
          Effect.Many([
            signal(MakeActive),
            inject(Perform(Move(Point(loc(mouse), None)))),
          ]);
        | 2 => inject(Perform(Select(Smart(2))))
        | 3 => inject(Perform(Select(Smart(3))))
        | _ => failwith("THEN PERISH")
        };
      | _ => Effect.Ignore
      };

    let toggle_button = (e: Pointer.Event.t, pointer_id: int) => {
      MouseState.pointerup(loc(e));
      PointerCapture.release(e.current_target, pointer_id);
      DragClass.remove(e.current_target);
      EdgeScroll.stop();
      Effect.Ignore;
    };

    let drag_select_or_hover = (pointer: Pointer.Event.t) => {
      let left_button_held = pointer.buttons land 1 != 0;
      if (!left_button_held && MouseState.is_button_down()) {
        /* Recover from stuck state: buttons bitmask says left is up
         * but MouseState thinks it's down (missed pointerup) */
        MouseState.reset();
        DragClass.remove(pointer.current_target);
        EdgeScroll.stop();
        Effect.Ignore;
      } else {
        let current_loc = loc(pointer);
        if (left_button_held && MouseState.is_button_down()) {
          MouseState.note_move(current_loc);
        };
        /* Suppress Resize while the cursor has never left the
         * pointerdown column (avoids spurious post-click scroll).
         * Once the cursor has departed, even mousemoves that return
         * to the down-loc dispatch Resize — this is required so the
         * selection can pass through zero-width when dragging back
         * across the anchor. */
        let at_down_loc_without_motion =
          !MouseState.has_left_down_loc()
          && Point.equals(current_loc, MouseState.get_down_loc());
        switch (pointer) {
        | { button: Left, _ }
            when
              left_button_held
              && MouseState.is_button_down()
              && !at_down_loc_without_motion =>
          let container = container_target(pointer.current_target);
          let pixel_loc = pointer.loc;
          /* Snapshot at mousemove time so edge-scroll fires with the
           * same chunkiness mode the user had selected. */
          let chunk_override = drag_chunkiness_override(pointer);
          EdgeScroll.update(
            ~container,
            ~client_x=float_of_int(pointer.loc.col),
            ~client_y=float_of_int(pointer.loc.row),
            ~on_scroll=() => {
              let goal =
                FontMetrics.get_goal(
                  ~font_metrics=globals.font_metrics,
                  container,
                  pixel_loc,
                );
              Bonsai.Effect.Expert.handle(
                ~on_exn=raise,
                inject(
                  Perform(Select(Resize(Point(goal, chunk_override)))),
                ),
              );
            },
          );
          inject(
            Perform(Select(Resize(Point(current_loc, chunk_override)))),
          );
        | _ => Effect.Ignore
        };
      };
    };

    let display_line_numbers: bool = lines && globals.settings.line_numbers;

    let key_handler_attr =
      if (!selected) {
        /* not selected: ignore keys (they bubble to Page); focusable via the tabindex below */
        Attr.empty;
      } else {
        let z = model.editor.state.zipper;
        /* Key.listener (not Key.handler): handler adds its own tabindex(0),
           duplicating this div's tabindex — vdom warns every render */
        Key.listener(~f=key => {
          /* 1. Check for arrow key escape at boundaries FIRST.
           *    Keyboard.handle_key_event always returns Some for arrows,
           *    so boundary escape must be checked before delegation. */
          switch (key) {
          | {
              key: D("ArrowLeft" | "ArrowUp"),
              shift: Up,
              meta: Up,
              ctrl: Up,
              alt: Up,
              _,
            }
              when
                z.caret == Outer
                && z.relatives.ancestors == []
                && Option.is_none(
                     fst(Siblings.neighbors(z.relatives.siblings)),
                   ) =>
            Effect.Many([Effect.Prevent_default, escape(Left)])
          | {
              key: D("ArrowRight" | "ArrowDown"),
              shift: Up,
              meta: Up,
              ctrl: Up,
              alt: Up,
              _,
            }
              when
                z.caret == Outer
                && z.relatives.ancestors == []
                && Option.is_none(
                     snd(Siblings.neighbors(z.relatives.siblings)),
                   ) =>
            Effect.Many([Effect.Prevent_default, escape(Right)])
          /* 2. Cmd/Ctrl + C/X/V, via the clipboard helpers above. */
          | {
              key: D("c" | "C"),
              sys: Mac,
              shift: Up,
              meta: Down,
              ctrl: Up,
              alt: Up,
              _,
            }
          | {
              key: D("c" | "C"),
              sys: PC,
              shift: Up,
              meta: Up,
              ctrl: Down,
              alt: Up,
              _,
            } =>
            Effect.Many([
              copy_selection(),
              Effect.Prevent_default,
              Effect.Stop_propagation,
            ])
          | {
              key: D("x" | "X"),
              sys: Mac,
              shift: Up,
              meta: Down,
              ctrl: Up,
              alt: Up,
              _,
            }
          | {
              key: D("x" | "X"),
              sys: PC,
              shift: Up,
              meta: Up,
              ctrl: Down,
              alt: Up,
              _,
            } =>
            Effect.Many([
              copy_selection(),
              Effect.Prevent_default,
              Effect.Stop_propagation,
              inject(Perform(Destruct(Local(Right, ByChar)))),
            ])
          | {
              key: D("v" | "V"),
              sys: Mac,
              shift: Up,
              meta: Down,
              ctrl: Up,
              alt: Up,
              _,
            }
          | {
              key: D("v" | "V"),
              sys: PC,
              shift: Up,
              meta: Up,
              ctrl: Down,
              alt: Up,
              _,
            } =>
            Effect.Many([
              paste_from_clipboard(),
              Effect.Prevent_default,
              Effect.Stop_propagation,
            ])
          | _ =>
            /* 3. Normal editor key handling:
             *    context menu → projector handoff → Keyboard */
            switch (Selection.handle_key_event(~selection=(), model, key)) {
            | Some(action) =>
              Effect.Many([
                Effect.Prevent_default,
                Effect.Stop_propagation,
                inject(action),
              ])
            | None => Effect.Ignore
            }
          }
        });
      };
    Node.div(
      ~attrs=[
        Attr.classes(
          ["cell-item", "code-editor"]
          @ (selected ? ["selected"] : [])
          @ (
            switch (edit_mode) {
            | ReadOnly => ["read-only"]
            | Editable(_) => []
            }
          )
          @ (display_line_numbers ? ["has-line-numbers"] : []),
        ),
        /* always focusable so a click gives DOM focus (caret/accent gated on :focus) */
        Attr.tabindex(0),
        /* Tag the active cell so a sidebar jump can move DOM focus to it
           (see JsUtil.active_cell_id / FocusEffect). */
        selected ? Attr.id(JsUtil.active_cell_id) : Attr.empty,
        key_handler_attr,
        Attr.on_contextmenu_js_of_ocaml(evt =>
          switch (Pointer.Event.mk(evt)) {
          | { button: Right, ctrl: Up, _ } =>
            Effect.Many([Effect.Stop_propagation, Effect.Prevent_default])
          | _ => Effect.Ignore
          }
        ),
        Attr.on_pointerdown_js_of_ocaml(evt =>
          move_or_select(
            ~touch=Pointer.Event.is_touch(evt),
            Pointer.Event.mk(evt),
            Pointer.Event.id_of(evt),
          )
        ),
        Attr.on_pointerup_js_of_ocaml(evt =>
          toggle_button(Pointer.Event.mk(evt), Pointer.Event.id_of(evt))
        ),
        Attr.on_mousemove_js_of_ocaml(evt =>
          drag_select_or_hover(Pointer.Event.mk(evt))
        ),
      ],
      display_line_numbers
        ? LineNumbers.View.view(
            model,
            globals.settings.relative_line_numbers,
            selected,
          )
          @ [code_view]
        : [code_view],
    );
  };
};
