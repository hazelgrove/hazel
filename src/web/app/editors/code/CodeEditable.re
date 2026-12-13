open Js_of_ocaml;
open Haz3lcore;
open Virtual_dom.Vdom;
open Util;
open Poly;

/* A selectable editable code container component with statics and type-directed code completion. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = CodeWithStatics.Model;

module Update = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t =
    | Perform(Action.t)
    | TAB
    | ContextMenu(ContextMenu.Model.action)
    /* Select the enclosing term, remembering the selection it grew from */
    | ExpandSelection
    /* Return to the selection the last ExpandSelection grew from */
    | ShrinkSelection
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
    | Structural(_) => u
    };

  let update =
      (~settings: Settings.t, action: t, model: Model.t): Updated.t(Model.t) => {
    let perform = (action: Action.t, model: Model.t) =>
      PerfMetrics.time_perform(~action, () =>
        Editor.Update.update(
          ~settings=settings.core,
          action,
          model.statics,
          model.dynamics,
          model.editor,
        )
      )
      |> (
        fun
        | Ok(editor) =>
          Model.{
            editor,
            statics: model.statics,
            dynamics: model.dynamics,
            context_menu: None,
            expansions: [],
          }
        | Error(err) => raise(Action.Failure.Exception(err))
      )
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
      |> model_step(action, model);
    /* (anchor, focus) of the selection, or the caret twice */
    let selection_ends = (model: Model.t): (Point.t, Point.t) => {
      let z = model.editor.state.zipper;
      let point = Zipper.Caret.point(model.editor.syntax.measured);
      Selection.is_empty(z.selection)
        ? (point(z), point(z))
        : (point(Zipper.toggle_focus(z)), point(z));
    };
    switch (action) {
    | ExpandSelection =>
      let from = selection_ends(model);
      let expansions = model.expansions;
      Updated.(
        {
          let* model = perform(Select(Term(Current)), model);
          {
            ...model,
            expansions:
              selection_ends(model) == from
                ? expansions : [from, ...expansions],
          };
        }
      );
    | ShrinkSelection =>
      switch (model.expansions) {
      | [] => model |> Updated.return_quiet
      | [(anchor, focus), ...expansions] =>
        Updated.(
          {
            let* model =
              perform(
                anchor == focus
                  ? Move(Point(focus, None))
                  : Select(PointToPoint((anchor, focus))),
                model,
              );
            {
              ...model,
              expansions,
            };
          }
        )
      }
    | Perform(action) =>
      /* Rapid input snaps instead of gliding: every qualifying action
         starts a fresh 125ms caret translate, so under key repeat the
         caret is perpetually mid-glide, visibly trailing the text.
         Animate only when the previous glide has had time to finish —
         discrete jumps keep the animation, bursts stay tight. */
      settings.core.flip_animations
      && Action.should_animate(action)
      && Animation.caret_glide_available()
        ? Animation.request([Animation.Actions.move("caret")]) : ();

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
  [@deriving (show({with_path: false}), sexp, yojson)]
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
         of_shortcut(
           ~action=action(Format(Action.pretty_at_default_width)),
           PrettyPrint,
         ),
       ]);
  };

  /* Focus the indicated probe (if any) */
  let focus_indicated_probe = (model: Model.t): option(Update.t) => {
    let z = model.editor.state.zipper;
    let refractors =
      z.refractors.manuals @ Id.Map.to_alist(z.refractors.multis.ephemerals);
    switch (Indicated.index(z)) {
    | Some(id) =>
      switch (
        List.findi(refractors, ~f=(_, (rid, _)) => rid == id)
        |> Option.map(~f=fst)
      ) {
      | Some(idx) => Some(Update.Perform(Project(Focus(idx, Probe, None))))
      | None => None
      }
    | None => None
    };
  };

  /* Focus a probe on the current line (for end-of-line bounce) */
  let focus_probe_on_row = (model: Model.t): option(Update.t) => {
    let z = model.editor.state.zipper;
    let measured = model.editor.syntax.measured;
    let caret_row = Zipper.Caret.point(measured, z).row;
    let refractors =
      z.refractors.manuals @ Id.Map.to_alist(z.refractors.multis.ephemerals);
    let probe_on_row =
      refractors
      |> (
        l =>
          List.findi(l, ~f=(_, (id, _)) =>
            switch (Measured.find_by_id(id, measured)) {
            | Some(m) => m.last.row == caret_row
            | None => false
            }
          )
          |> Option.map(~f=fst)
      );
    switch (probe_on_row) {
    | Some(idx) => Some(Update.Perform(Project(Focus(idx, Probe, None))))
    | None => None
    };
  };

  let handle_key_event =
      (~selection as (), model: Model.t): (Key.t => option(Update.t)) =>
    fun
    | {key: D("Escape"), _} when is_command_palette_open() =>
      /* Let Escape bubble so NinjaKeys can close itself. */
      None
    | {key: D("Tab"), sys: _, shift: Up, meta: Up, ctrl: Up, alt: Up, _} =>
      Some(Update.TAB)
    | {key: D("Enter"), meta: Up, ctrl: Up, alt: Up, _}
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
    | {key: D("Enter"), sys: PC, shift: Up, meta: Up, ctrl: Down, alt: Up, _} =>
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
    | {key: D("End"), sys: PC, shift: Up, meta: Up, ctrl: Up, alt: Up, _}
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
    | {key: D("/"), sys: Mac, shift: Up, meta: Down, ctrl: Up, alt: Up, _}
    | {key: D("/"), sys: PC, shift: Up, meta: Up, ctrl: Down, alt: Up, _} =>
      Some(Update.Perform(ToggleLineComment))
    /* Cmd+. (Mac) / Ctrl+. (PC) opens context menu - VS Code Quick Fix convention */
    | {key: D("."), sys: Mac, shift: Up, meta: Down, ctrl: Up, alt: Up, _}
    | {key: D("."), sys: PC, shift: Up, meta: Up, ctrl: Down, alt: Up, _} =>
      Some(Update.ContextMenu(ContextMenu.Model.Open))
    /* Shift+F10 opens context menu (VS Code convention) */
    | {key: D("F10"), sys: _, shift: Down, meta: Up, ctrl: Up, alt: Up, _} =>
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
    switch (TermData.root_piece(id, model.editor.syntax.term_data)) {
    | Some(_) => Some(Perform(Move(Goal(TileId(id)))))
    | None => None
    };
  };
};

module View = {
  type event =
    | MakeActive;

  let container_target = (current_target: Js.opt(Js.t(Dom_html.element))) =>
    current_target
    |> Js.Opt.get(_, _ => failwith(""))
    |> JsUtil.get_child_with_class(_, "code-container")
    |> OptUtil.value_exn(
         ~none=Invalid_argument("CodeEditable.View.container_target"),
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

  /* Where a click falls in the multi-click cycle MouseState counts. */
  type click =
    | Single
    | Double
    | Triple;

  let click_of_count = (count: int): click =>
    switch (count mod 3) {
    | 0 => Single
    | 1 => Double
    | _ => Triple
    };

  /* The hidden text input every editable editor types through. Keystrokes
   * and `input` events originate here (see InputEvent), and it is what a
   * phone raises its keyboard for. Focused with preventScroll: the editor
   * scrolls the caret into view itself. */
  let input_class = "code-editor-input";

  let focus_input = (editor: Js.t(Dom_html.element)): unit =>
    JsUtil.get_child_with_class(editor, input_class)
    |> Option.iter(~f=FocusEffect.focus_no_scroll);

  /* The input text already dispatched to the editor, which the next `input`
   * event is diffed against. Reset when the caret moves or the input loses
   * focus: the IME's word in progress no longer applies. */
  let composed: ref(string) = ref("");

  /* A touch held in place opens the context menu, since there is no right
   * button. Armed on a touch pointerdown; a pointerup, a pointercancel or
   * the next pointerdown disarms it. */
  module LongPress = {
    let delay_ms = 500.0;
    let timer: ref(option(Dom_html.timeout_id_safe)) = ref(None);
    let is_armed = (): bool => Option.is_some(timer^);
    let cancel = (): unit =>
      switch (timer^) {
      | Some(id) =>
        Dom_html.clearTimeout(id);
        timer := None;
      | None => ()
      };
    let arm = (f: unit => unit): unit => {
      cancel();
      timer :=
        Some(
          Dom_html.setTimeout(
            () => {
              timer := None;
              f();
            },
            delay_ms,
          ),
        );
    };
  };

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
                   List.nth(i.delimiters, 0)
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
        /* quiver off: clear stale claims so probes don't stack
           against phantom boxes (QuiverDec.view resets on entry) */
        : {
          RowOffsets.reset();
          [];
        }
    );
  };

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~edit_mode: EditMode.t(Update.t, unit),
        ~read_only: bool=false,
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
      | Editable({inject, _}) => inject
      };
    let escape =
      switch (edit_mode) {
      | ReadOnly => (_ => Ui_effect.Ignore)
      | Editable({escape, _}) => escape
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
    /* On a touch screen, as wide as the editor shows without scrolling
       sideways; elsewhere the default. */
    let pretty_print_width = () =>
      switch (
        JsUtil.coarse_pointer()
          ? Js.Opt.to_option(
              Dom_html.document##querySelector(
                Js.string(".code-editor.selected .code-container"),
              ),
            )
          : None
      ) {
      | Some(container) =>
        JsUtil.columns_fitting(
          ~col_width=globals.font_metrics.col_width,
          container,
        )
      | None => Haz3lcore.PrettySegment.default_settings.width
      };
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
      | ExpandSelection => inject(ExpandSelection)
      | ShrinkSelection => inject(ShrinkSelection)
      | PrettyPrint =>
        Effect.bind(Effect.of_sync_fun(pretty_print_width, ()), ~f=width =>
          inject(Perform(Format(Pretty({width: width}))))
        )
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
            ~elaborated=model.statics.elaborated,
            ~zipper=model.editor.state.zipper,
            ~can_shrink=!List.is_empty(model.expansions),
            ~dispatch_menu=a => inject(ContextMenu(a)),
            ~dispatch_action=perform_from_menu,
            model.context_menu,
            key_str,
          ),
      (),
    );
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
                    Attr.on_wheel(_ =>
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
                  ~elaborated=model.statics.elaborated,
                  ~font_metrics=globals.font_metrics,
                  ~model=model.context_menu,
                  ~can_shrink=!List.is_empty(model.expansions),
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
    let incr_eval_overlay =
      switch (
        predicted_reuse,
        globals.settings.show_incremental_deco || pending_eval_ids != [],
      ) {
      | (Some(predicted_reuse), true) => [
          Node.div(
            ~attrs=[Attr.classes(["code-deco", "incremental-deco"])],
            [
              Highlight.incr_eval(
                ~font_metrics=globals.font_metrics,
                ~syntax=model.editor.syntax,
                ~pending_eval_ids,
                ~show_active_eval,
                ~show_frozen=globals.settings.show_incremental_deco,
                predicted_reuse,
              ),
            ],
          ),
        ]
      | (None, _)
      | (Some(_), false) => []
      };
    let overlays =
      incr_eval_overlay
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
              Measured.find_p(ListUtil.last(content), measured),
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

    /* The menu acts on this editor, so it becomes the active one. A click
       inside the selection keeps it (so the menu's Cut/Copy apply to it);
       outside, the caret moves to the click location as a plain click
       would before the menu opens. */
    let open_context_menu = (mouse: Pointer.Event.t) =>
      Effect.Many(
        [signal(MakeActive)]
        @ (
          click_in_selection(loc(mouse))
            ? [] : [inject(Perform(Move(Point(loc(mouse), None))))]
        )
        @ [inject(ContextMenu(ContextMenu.Model.Toggle))],
      );

    /* Abort the gesture in progress: a pointercancel (the browser took the
       touch for scrolling) or a pointerup that never arrived. */
    let cancel_gesture = (target: Js.opt(Js.t(Dom_html.element))): unit => {
      MouseState.reset();
      DragClass.remove(target);
      EdgeScroll.stop();
      LongPress.cancel();
    };

    /* Keystrokes go to this editor's hidden input from here on; whatever
       the IME was composing is stale once the caret moves. */
    let take_focus = (mouse: Pointer.Event.t): unit => {
      Js.Opt.iter(mouse.current_target, focus_input);
      composed := "";
    };

    let click_effect = (mouse: Pointer.Event.t, click: click) =>
      switch (click) {
      | Single =>
        Effect.Many([
          signal(MakeActive),
          inject(Perform(Move(Point(loc(mouse), None)))),
        ])
      | Double => inject(Perform(Select(Smart(2))))
      | Triple => inject(Perform(Select(Smart(3))))
      };

    let move_or_select = (mouse: Pointer.Event.t, pointer_id: int) => {
      LongPress.cancel();
      /* virtual_dom has neither on_pointercancel nor on_pointermove; raw
         handlers, set per gesture */
      Js.Opt.iter(
        mouse.current_target,
        editor => {
          let editor = Js.Unsafe.coerce(editor);
          editor##.onpointercancel :=
            Dom.handler(_ => {
              cancel_gesture(mouse.current_target);
              Js._true;
            });
          /* A touch that leaves its cell is a scroll (not every browser
             sends pointercancel for one): neither a tap nor a long-press. */
          editor##.onpointermove :=
            Dom.handler(evt => {
              let pointer = Pointer.Event.mk(evt);
              switch (pointer.pointer_type) {
              | Touch when MouseState.is_button_down() =>
                MouseState.note_move(loc(pointer));
                if (MouseState.has_left_down_loc()) {
                  LongPress.cancel();
                };
              | Touch
              | Mouse
              | Pen => ()
              };
              Js._true;
            });
        },
      );
      switch (mouse) {
      | {pointer_type: Touch, button: Left, _} =>
        /* A touch commits nothing until it lifts: the browser may still take
           it to scroll (pointercancel), or LongPress may claim it. The tap,
           with the caret move and the keyboard, happens in toggle_button. */
        MouseState.pointerdown(loc(mouse));
        LongPress.arm(() =>
          Bonsai.Effect.Expert.handle(open_context_menu(mouse))
        );
        Effect.Ignore;
      | {button: Left, shift: Down, _} =>
        /* Shift+click extends (or starts) a selection and arms a
         * drag-resize. Registered without click-counting so a
         * following plain click starts a fresh streak. */
        take_focus(mouse);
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
      | {button: Left, sys: PC, ctrl: Down, _}
      | {button: Left, sys: Mac, meta: Down, _} =>
        take_focus(mouse);
        Effect.Many([
          signal(MakeActive),
          inject(Perform(Move(Point(loc(mouse), None)))),
          inject(Perform(Move(Goal(BindingSiteOfIndicatedVar)))),
        ]);
      | {button: Right, ctrl, _} when ctrl != Down =>
        take_focus(mouse);
        Effect.Many([Effect.Prevent_default, open_context_menu(mouse)]);
      | {button: Left, _} =>
        take_focus(mouse);
        MouseState.pointerdown(loc(mouse));
        DragClass.add(mouse.current_target);
        let click = click_of_count(MouseState.count());
        switch (click) {
        | Single =>
          /* prepare to drag if the mouse moves */
          PointerCapture.set(mouse.current_target, pointer_id)
        | Double
        | Triple => ()
        };
        click_effect(mouse, click);
      | _ => Effect.Ignore
      };
    };

    let toggle_button = (e: Pointer.Event.t, pointer_id: int) => {
      /* A touch lifting in the cell it pressed, while LongPress is still
         armed, was neither taken for a scroll, moved, nor held: a tap. */
      let tap =
        switch (e.pointer_type) {
        | Touch
            when
              LongPress.is_armed()
              && Point.equals(loc(e), MouseState.get_down_loc()) =>
          Some(click_of_count(MouseState.count()))
        | Touch
        | Mouse
        | Pen => None
        };
      LongPress.cancel();
      MouseState.pointerup(loc(e));
      PointerCapture.release(e.current_target, pointer_id);
      DragClass.remove(e.current_target);
      EdgeScroll.stop();
      switch (tap) {
      | Some(click) =>
        take_focus(e);
        click_effect(e, click);
      | None => Effect.Ignore
      };
    };

    let drag_select_or_hover = (pointer: Pointer.Event.t) => {
      let left_button_held = pointer.buttons land 1 != 0;
      if (!left_button_held && MouseState.is_button_down()) {
        /* Recover from stuck state: buttons bitmask says left is up
         * but MouseState thinks it's down (missed pointerup) */
        cancel_gesture(pointer.current_target);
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
        | {button: Left, _}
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
            ~client_y=float_of_int(pointer.loc.row),
            ~on_scroll=() => {
              let goal =
                FontMetrics.get_goal(
                  ~font_metrics=globals.font_metrics,
                  container,
                  pixel_loc,
                );
              Bonsai.Effect.Expert.handle(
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
    let handle_input = (evt: Js.t(Dom_html.event), value: string) => {
      let is_composing =
        Js.Optdef.case(
          Js.Unsafe.coerce(evt)##.isComposing,
          () => false,
          Js.to_bool,
        );
      let actions = InputEvent.actions_of_input(~composed=composed^, value);
      if (is_composing) {
        composed := value;
      } else {
        composed := "";
        Js.Opt.iter(evt##.target, target =>
          Js.Unsafe.coerce(target)##.value := Js.string("")
        );
      };
      Effect.Many(List.map(~f=a => inject(Perform(a)), actions));
    };
    /* Read-only editors (CodeSelectable) take keys on the div itself: no
       input, so a phone does not raise a keyboard for them. */
    let input =
      switch (edit_mode) {
      | Editable(_) when !read_only => [
          Node.textarea(
            ~attrs=[
              Attr.classes([input_class]),
              Attr.tabindex(-1),
              Attr.create("aria-hidden", "true"),
              Attr.create("autocomplete", "off"),
              Attr.create("autocorrect", "off"),
              Attr.create("autocapitalize", "off"),
              Attr.on_input(handle_input),
              Attr.on_blur(_ => {
                composed := "";
                Effect.Ignore;
              }),
            ],
            [],
          ),
        ]
      | _ => []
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
        /* always focusable so a click gives DOM focus, which on_focus hands to
           the hidden input (caret/accent gated on :focus-within) */
        Attr.tabindex(0),
        /* Tag the active cell so a sidebar jump can move DOM focus to it
           (see JsUtil.active_cell_id / FocusEffect). */
        selected ? Attr.id(JsUtil.active_cell_id) : Attr.empty,
        key_handler_attr,
        Attr.on_focus(evt => {
          Js.Opt.iter(evt##.currentTarget, focus_input);
          Effect.Ignore;
        }),
        /* Hazel's own menu opened on the right-button pointerdown, or
           opens from LongPress for a touch; neither wants the browser's.
           Ctrl+right-click and the keyboard's Menu key keep it. */
        Attr.on_contextmenu(evt =>
          switch (Pointer.Event.mk(evt)) {
          | {button: Right, ctrl: Up, _}
          | {pointer_type: Touch, _} =>
            Effect.Many([Effect.Stop_propagation, Effect.Prevent_default])
          | _ => Effect.Ignore
          }
        ),
        Attr.on_pointerdown(evt =>
          move_or_select(Pointer.Event.mk(evt), Pointer.Event.id_of(evt))
        ),
        Attr.on_pointerup(evt =>
          toggle_button(Pointer.Event.mk(evt), Pointer.Event.id_of(evt))
        ),
        Attr.on_mousemove(evt =>
          drag_select_or_hover(Pointer.Event.mk(evt))
        ),
      ],
      input
      @ (
        display_line_numbers
          ? LineNumbers.View.view(
              model,
              globals.settings.relative_line_numbers,
              selected,
            )
            @ [code_view]
          : [code_view]
      ),
    );
  };
};
