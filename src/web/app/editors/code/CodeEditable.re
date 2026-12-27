/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Js_of_ocaml;
open Haz3lcore;
open Virtual_dom.Vdom;
open Util;
open Poly;

/* A selectable editable code container component with statics and type-directed code completion. */
// This file follows conventions in [docs/ui-architecture.md]

module Model = CodeWithStatics.Model;

module Update = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Perform(Action.t)
    | RenameField(RenameField.action)
    | TAB
    | CopySelection(bool)
    | ContextMenu(ContextMenu.Model.action)
    | DebugConsole(string);

  exception CantReset;

  /* Setting, changing or clearing a pin is an undo step, whichever action
   * did it. Other focus moves stay out of history, as Action.is_historic
   * says: this deliberately overrides it for SampleFocus. */
  let pin_step =
      (before: Model.t, u: Updated.t(Model.t)): Updated.t(Model.t) => {
    let pin = (m: Model.t) =>
      m.editor.state.zipper.refractors.sample_focus.pinned;
    let equal = Option.equal(List.equal(Language.Id.equal));
    u.historic
      ? u : Updated.step_if_changed(equal, pin(before), pin(u.model), u);
  };

  /* A SetModel is an undo step only if undo would visibly restore
   * something. Probe actions that change only global settings (held
   * outside the undo snapshot) return the model as it was. */
  let model_step =
      (action: Action.t, before: Model.t, u: Updated.t(Model.t))
      : Updated.t(Model.t) => {
    let set = (idx, kind, new_model, ~drag) => {
      let old_model =
        ProjectorPerform.model_at(
          ~projector_list=before.editor.syntax.projector_list,
          ~projectors=before.editor.syntax.projectors,
          before.editor.state.zipper,
          kind,
          idx,
        );
      switch (old_model) {
      | Some(old_model) =>
        let u =
          Updated.step_if_changed(String.equal, old_model, new_model, u);
        {
          ...u,
          drag:
            Option.map(drag, ~f=id =>
              Updated.{
                id,
                before: old_model,
                after: new_model,
              }
            ),
        };
      | None => u
      };
    };
    switch (action) {
    | Project(SetModel(idx, kind, new_model, drag)) =>
      set(idx, kind, new_model, ~drag)
    | Project(ResetModel(idx, kind, new_model)) =>
      set(idx, kind, new_model, ~drag=None)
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
    | Unselect
    | Destruct(_)
    | Insert(_)
    | Put_down
    | ApplyCompletion(_)
    | Introduce
    | Rename(_)
    | Probe(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | EditEntries(_)
    | Structural(_) => u
    };
  };

  /* The actions that ask statics what the term at the caret, or a probed one,
   * is. Typing asks too, and makes do with what it has: it is what statics
   * waits for. SlideCommands holds back the same ones. */
  let reads_term_info = (action: Action.t, z: Zipper.t): bool =>
    switch (action) {
    | Probe(ToggleManual | ToggleAuto | ToggleStatics | StepInto(_) | Pin(_))
    | Rename(_)
    | Introduce
    | Select(Term(Current) | Smart(_))
    | Move(Goal(BindingSiteOfIndicatedVar | NextProblem(_)))
    | Project(SetIndicated(_))
    | Buffer(Set(TyDi)) => true
    | Buffer(Accept) => z.selection.mode == Buffer(Unparsed)
    | Insert(" ") =>
      Option.exists(TyDi.token_to_left(z), ~f=Language.Token.is_livelit)
    /* Each by name: one that asks and is not above acts on no answer. */
    | Probe(RemoveAll | ShowSteps(_) | HideSteps)
    | Select(
        All | PointToPoint(_) | Resize(_) | Tile(_) | Term(Id(_)) |
        ToggleFocus |
        SetFocus(_),
      )
    | Move(
        Start | End | Line(_) | Local(_) | Vertical(_) | Point(_) |
        Goal(Hole(_) | TileId(_)),
      )
    | Project(
        SampleFocus(_) | RemoveIndicated | NewlineInString | JoinTextLines(_) |
        SetSyntax(_) |
        SetModel(_) |
        ResetModel(_) |
        Focus(_) |
        Escape(_) |
        EscapeToLineEnd(_),
      )
    | Buffer(Set(LLM(_)) | Clear)
    | Insert(_)
    | Reparse
    | Paste(_)
    | Copy
    | Cut
    | Unselect
    | Destruct(_)
    | Put_down
    | ApplyCompletion(_)
    | Format(_)
    | AdjustIndent(_)
    | ToggleLineComment
    | EditEntries(_)
    /* it looks for statics of this very program itself */
    | Structural(_) => false
    };

  let opens_context_menu =
      (action: ContextMenu.Model.action, model: Model.t): bool =>
    switch (action) {
    | Open => true
    /* the right click */
    | Toggle => !Model.context_menu_is_open(model)
    | Close
    | Up
    | Down
    | EnterSubmenu(_)
    | BackSubmenu
    | SetSelected(_) => false
    };

  let tab_action = (model: Model.t): Action.t => {
    let z = model.editor.state.zipper;
    Selection.is_buffer(z.selection)
      ? Buffer(Accept)
      : (
        /* caret pinned to a quiver chip: Tab dispatches that
           obligation (CompletionQuery.tab_action — the same list
           the quiver draws at the caret), whether or not an inline
           buffer is showing (buffers only appear on edits; the
           chip is always live) */
        switch (
          CompletionQuery.tab_action(
            ~root=model.editor.root,
            ~seg=CompletionQuery.engine_seg(~syntax=model.editor.syntax, z),
            z,
          )
        ) {
        | Some(a) => a
        | None =>
          Zipper.can_put_down(z)
            ? Put_down : Move(Goal(NextProblem(Right)))
        }
      );
  };

  let reads_statics = (action: t, model: Model.t): bool =>
    switch (action) {
    | Perform(action) => reads_term_info(action, model.editor.state.zipper)
    | RenameField(Open(_)) => true
    | RenameField(Submit(field, name)) =>
      Option.is_some(field.site) && !String.equal(field.name, name)
    | ContextMenu(action) => opens_context_menu(action, model)
    | TAB => reads_term_info(tab_action(model), model.editor.state.zipper)
    | RenameField(Cancel)
    | CopySelection(_)
    | DebugConsole(_) => false
    };

  let update =
      (~check_rename=?, ~settings: Settings.t, action: t, model: Model.t)
      : Updated.t(Model.t) => {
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
    let model =
      if (CachedStatics.outdated(model.statics)
          && reads_statics(action, model)) {
        {
          ...model,
          statics:
            CachedStatics.up_to_date(
              model.editor.state.zipper,
              model.statics,
            ),
        };
      } else {
        model;
      };
    let perform = (action: Action.t, model: Model.t) => {
      let edited =
        PerfMetrics.time_perform(~action, () =>
          Editor.Update.update(
            ~check_rename?,
            ~settings=settings.core,
            action,
            model.statics,
            model.dynamics,
            model.editor,
          )
        )
        |> (
          fun
          | Ok(editor) => {
              ...model,
              editor,
              context_menu: None,
              rename: None,
            }
          | Error(err) => raise(Action.Failure.Exception(err))
        );
      edited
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
             | Rename(_) =>
               /* The edit has already been checked. Consume its results immediately. */
               CodeWithStatics.StaticsDebounce.force_on_next := true;
               Never;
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
                 ResetModel(_) |
                 Focus(_) |
                 Escape(_) |
                 EscapeToLineEnd(_),
               )
             | Unselect
             | EditEntries(_)
             | Structural(_)
             | Probe(_) => Never
             };
           },
         )
      |> model_step(action, model)
      |> pin_step(model);
    };
    switch (action) {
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
    /* Read the live selection, including any keys since the last draw.
       Keep clipboard writes out of the log and hence out of replay. */
    | CopySelection(shown) =>
      let z = model.editor.state.zipper;
      let Printer.{ segment, text, is_whole } = Printer.copied(~shown, z);
      /* A trimmed sub-token must re-parse on paste. */
      if (is_whole && !selection_has_refractors(z.refractors, segment)) {
        Haz3lcore.Parser.set_segment_cache(Some(segment), text);
      };
      JsUtil.copy_text(text);
      Updated.return_quiet(model);
    | RenameField(Open(row)) =>
      let rename =
        RenameField.start(
          ~settings=settings.core,
          row,
          model.editor,
          model.statics,
        );
      Updated.return_quiet({
        ...model,
        context_menu: None,
        rename: Some(rename),
      });
    | RenameField(Cancel) =>
      Updated.return_quiet({
        ...model,
        rename: None,
      })
    | RenameField(Submit(field, name)) =>
      switch (field.site) {
      | None => Updated.return_quiet(model)
      | Some(_) when String.equal(field.name, name) =>
        Updated.return_quiet({
          ...model,
          rename: None,
        })
      | Some(site) =>
        switch (perform(Rename(Some(site), name), model)) {
        | updated => updated
        | exception (Action.Failure.Exception(CantRename(reason))) =>
          Updated.return_quiet({
            ...model,
            rename:
              Some({
                ...field,
                error: Some(reason),
              }),
          })
        }
      }
    | DebugConsole(key) =>
      DebugConsole.print(~settings, model, key);
      model |> Updated.return_quiet;
    | ContextMenu(action) =>
      let new_state =
        ContextMenu.WithContext.update(
          ~info_map=PageStatics.of_cache(model.statics),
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
      perform(tab_action(model), model)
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
        /* the one the editor is drawn with */
        ~takes: ContextMenu.command => bool,
        model: Model.t,
      )
      : cursor(Update.t) => {
    let offers =
      List.filter_map(~f=((action: Action.t, shortcut)) =>
        takes(Perform(action))
          ? Some(
              ContextualAction.of_shortcut(
                ~action=inject(Perform(action)),
                shortcut,
              ),
            )
          : None
      );
    {
      ...
        CodeWithStatics.Model.get_cursor_info(model)
        |> map_opt(a => takes(Perform(a)) ? Some(Update.Perform(a)) : None),
      editor_read_only: ContextMenu.is_read_only(~takes),
      implied_hole:
        Lazy.from_fun(() =>
          ImpliedHole.at_caret(
            ~root=model.editor.root,
            ~syntax=model.editor.syntax,
            ~statics=model.statics,
            model.editor.state.zipper,
          )
        ),
    }
    |> Cursor.with_actions(
         (
           takes(RenameSymbol)
             ? [
               ContextualAction.of_shortcut(
                 ~action=inject(RenameField(Open(None))),
                 RenameSymbol,
               ),
             ]
             : []
         )
         @ offers([
             /* Navigation */
             (Move(Goal(BindingSiteOfIndicatedVar)), GoToDefinition),
             (Move(Goal(NextProblem(Left))), GoToPreviousProblem),
             (Move(Goal(NextProblem(Right))), GoToNextProblem),
             /* Selection */
             (Select(Term(Current)), SelectCurrentTerm),
             (Select(All), SelectAll),
             (Select(ToggleFocus), ToggleSelectionFocus),
             (Select(SetFocus(Left)), SetSelectionFocusLeft),
             (Select(SetFocus(Right)), SetSelectionFocusRight),
             (
               Select(Resize(Local(Left, ByToken))),
               ExtendSelectionLeftByToken,
             ),
             (
               Select(Resize(Local(Right, ByToken))),
               ExtendSelectionRightByToken,
             ),
             /* Projection */
             (Project(SetIndicated(Specific(Fold))), Fold),
             (Probe(ToggleManual), Probe),
             (Probe(ToggleStatics), Statics),
             (Project(SetIndicated(ChooseLivelit)), Livelit),
             /* Editor tools */
             (Buffer(Set(TyDi)), TydiAssistant),
             (Reparse, ReparseCurrentEditor),
             (Introduce, Introduce),
             (Format(Indent), ReIndent),
             (Format(Spacing), NormalizeSpacing),
             (Format(Pretty), PrettyPrint),
           ]),
       );
  };

  let focus_probe =
      (~takes: ContextMenu.command => bool, idx: int): option(Update.t) => {
    let focus = Action.Project(Focus(idx, Probe, None));
    takes(Perform(focus)) ? Some(Update.Perform(focus)) : None;
  };

  /* Focus the indicated probe (if any) */
  let focus_indicated_probe = (~takes, model: Model.t): option(Update.t) => {
    let z = model.editor.state.zipper;
    let refractors =
      z.refractors.manuals @ Id.Map.to_alist(z.refractors.multis.ephemerals);
    ProbeTargets.indicated(~info_map=PageStatics.of_cache(model.statics), z)
    |> Option.bind(~f=id =>
         List.findi(refractors, ~f=(_, (rid, _)) => rid == id)
       )
    |> Option.bind(~f=((idx, _)) => focus_probe(~takes, idx));
  };

  /* Focus a probe on the current line (for end-of-line bounce) */
  let focus_probe_on_row = (~takes, model: Model.t): option(Update.t) => {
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
    |> Option.bind(~f=((idx, _)) => focus_probe(~takes, idx));
  };

  let handle_key_event =
      (~selection as (), ~takes, model: Model.t): (Key.t => option(Update.t)) =>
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
      switch (focus_indicated_probe(~takes, model)) {
      | Some(_) as result => result
      | None => focus_probe_on_row(~takes, model)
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

/* Decides whether the overlay has content (there is a cache and the
   deco is shown or evaluation is pending); the slot is kept either way. */
let incr_eval_overlay_for =
    (~incr_eval: option('a), ~show: bool, content: 'a => Node.t)
    : list(Node.t) =>
  incr_eval_overlay(
    switch (incr_eval, show) {
    | (Some(incr_eval), true) => Some(content(incr_eval))
    | (Some(_), false)
    | (None, true)
    | (None, false) => None
    },
  );

/* A clipboard that holds no text (an image, say) is read as "". */
let paste_of_clipboard =
    (z: Haz3lcore.Zipper.t, text: string): option(Haz3lcore.Action.t) =>
  String.is_empty(text)
    ? None : Some(Paste(Haz3lcore.Parser.prepare_clipboard(z, text)));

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
        ~rename,
        ~expand_selection=false,
        ~root: Sort.t,
        ~syntax: CachedSyntax.t,
        ~info_map: PageStatics.t,
        ~globals: Globals.t,
        ~on_apply: option(Id.t => Ui_effect.t(unit))=None,
        z: Zipper.t,
      ) => {
    /* one segment + one completion shared by every completion-aware
       decoration (the frame's segment: the inspector's and statics' too);
       lazy so healthy-code renders with quiver off never pay them */
    let engine_seg =
      Lazy.from_fun(() => CompletionQuery.engine_seg(~syntax, z));
    let completion =
      Lazy.from_fun(() =>
        CanonicalCompletion.for_editor(~root, Lazy.force(engine_seg))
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
            PageStatics.refine_sort(~info_map, ~id, mold_out),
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
        ~highlights=?
          Option.map(rename, ~f=(r: RenameField.t) => r.highlights),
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
            ~root,
            ~flagpole=globals.settings.quiver_flagpole,
            ~head_padding=
              CompletionQuery.chip_at_caret(
                ~root,
                ~seg=Lazy.force(engine_seg),
                z,
              )
              |> Option.bind(_, ~f=(i: CanonicalCompletion.insertion) =>
                   List.hd(i.delimiters)
                 )
              |> Option.bind(_, ~f=(d: CanonicalCompletion.delimiter_info) =>
                   Option.is_none(d.typed_len)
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
              CompletionQuery.chips_at_caret(
                ~root,
                ~seg=Lazy.force(engine_seg),
                z,
              ),
            Lazy.force(engine_seg),
          ),
        ]
        : []
    );
  };

  type key_dispatch =
    | Escape(Direction.t)
    | Copy
    | Cut
    | Paste
    | Action(Update.t)
    | Ignore;

  /* Whether nothing is beside a bare caret on this side in the whole editor. */
  let at_edge = (side: Direction.t, z: Zipper.t): bool => {
    let (l, r) = Siblings.neighbors(z.relatives.siblings);
    let neighbor =
      switch (side) {
      | Left => l
      | Right => r
      };
    z.caret == Outer
    && List.is_empty(z.relatives.ancestors)
    && Option.is_none(neighbor);
  };

  /* Keyboard has decoded the move. Decide handoffs where the live caret
     is known: in the listener for a single editor, in Here for a stack. */
  let move_handoff =
      (~takes: ContextMenu.command => bool, model: Model.t, move: Action.move) => {
    let z = model.editor.state.zipper;
    if (!Haz3lcore.Selection.is_empty(z.selection)) {
      None;
    } else {
      switch (move) {
      | Local(d, ByChar) when at_edge(d, z) => Some(`Escape(d))
      | Vertical(Up, ByChar) when at_edge(Left, z) => Some(`Escape(Left))
      | Vertical(Down, ByChar) when at_edge(Right, z) =>
        Some(`Escape(Right))
      | Line(Right)
          when Zipper.linebreak_on(Right, Zipper.generalized_neighbors(z)) =>
        Selection.focus_probe_on_row(~takes, model)
        |> Option.map(~f=a => `Action(a))
      | Local(d, ByChar) =>
        ProjectorView.key_handoff(
          model.editor,
          d,
          model.editor.syntax.projector_list,
        )
        |> Option.filter(~f=action =>
             takes(ContextMenu.Perform(Project(action)))
           )
        |> Option.map(~f=action => `Action(Update.Perform(Project(action))))
      | Local(_)
      | Vertical(_)
      | Line(_)
      | Point(_)
      | Goal(_)
      | Start
      | End => None
      };
    };
  };

  /* Pure key-event dispatch for the active code editor: bare-caret
   * navigation handoffs, clipboard shortcuts, then normal editor handling.
   * Extracted from the Vdom listener so arrow-key behavior is directly
   * testable. */
  let dispatch_key =
      (
        ~takes: ContextMenu.command => bool,
        ~handoff=true,
        model: Model.t,
        key: Key.t,
      )
      : key_dispatch =>
    switch (key) {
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
      Copy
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
      Cut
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
      Paste
    /* DOM key names are open-ended. Only clipboard shortcuts need a
       separate dispatch here. Let the editor decode every other key. */
    | _ =>
      switch (Selection.handle_key_event(~selection=(), ~takes, model, key)) {
      | Some(Perform(Move(move)) as action) when handoff && key.ctrl == Up =>
        switch (move_handoff(~takes, model, move)) {
        | Some(`Escape(d)) => Escape(d)
        | Some(`Action(a)) => Action(a)
        | None => Action(action)
        }
      | Some(action) => Action(action)
      | None => Ignore
      }
    };

  /* ~lines defaults to false here, unlike CellEditor.View.view (which
     defaults to true and so honours the Line Numbers setting for every
     program cell): this raw editor is also used directly for inline program
     fragments (the stepper's rewrite, scrutinee and pattern editors, and
     evaluation/stepper results via CodeSelectable), which should not show
     line numbers, so program cells opt in via CellEditor. */
  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~edit_mode: EditMode.t(Update.t, unit),
        /* what this editor takes: its menu, keys, probes and projectors offer
           nothing else */
        ~takes: ContextMenu.command => bool,
        ~overlays: list(Node.t)=[],
        ~lines: bool=false,
        ~cull: bool=false,
        ~dynamics: Language.Dynamics.Map.t,
        ~drawer: Id.t => option(Node.t)=_ => None,
        ~proofs=[],
        ~incr_eval: option(Language.EvaluatorState.incr_eval)=?,
        ~pending_eval_ids: list(Id.t)=[],
        ~show_active_eval: bool=false,
        ~expand_selection=?,
        ~keys_on_focus=false,
        ~shown,
        model: Model.t,
      ) => {
    let selected = EditMode.is_active(edit_mode);
    let takes =
      switch (edit_mode) {
      | ReadOnly => (_ => false)
      | Editable(_) => takes
      };
    let read_only = ContextMenu.is_read_only(~takes);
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
    let copy_selection = () => inject(CopySelection(shown));
    let paste_from_clipboard = () =>
      Effect.bind(JsUtil.read_clipboard(), ~f=text =>
        switch (paste_of_clipboard(model.editor.state.zipper, text)) {
        | Some(action) => inject(Perform(action))
        | None => Effect.Ignore
        }
      );
    /* Copy before the command changes the selection. Paste starts an
       async read and closes the menu immediately. */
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
      | RenameSymbol => inject(RenameField(Open(None)))
      | Perform(a) => inject(Perform(a))
      };
    /* Sync document-level listeners (click-outside + keyboard) for the
     * context menu. Keys are dispatched at capture phase so the editor's
     * window-level handler doesn't see them while the menu is open. Only the
     * selected cell draws one, so the other cells have no say. */
    if (selected) {
      ContextMenuListener.sync(
        ~owner=ContextMenu.element_id,
        ~menu_open=Model.context_menu_is_open(model),
        ~on_close=() => inject(ContextMenu(ContextMenu.Model.Close)),
        ~handle_key=
          key_str =>
            ContextMenu.WithContext.handle_listener_key(
              ~takes,
              ~info_map=PageStatics.of_cache(model.statics),
              ~zipper=model.editor.state.zipper,
              ~dispatch_menu=a => inject(ContextMenu(a)),
              ~dispatch_action=perform_from_menu,
              model.context_menu,
              key_str,
            ),
        (),
      );
    };
    let edit_decos =
      selected
        ? deco(
            ~rename=model.rename,
            ~expand_selection?,
            ~root=model.editor.root,
            ~syntax=model.editor.syntax,
            ~info_map=PageStatics.of_cache(model.statics),
            ~globals,
            ~on_apply=
              Some(id => inject(Perform(ApplyCompletion(One(id))))),
            model.editor.state.zipper,
          )
          @ [
            Arms.Refractors.all(
              ~font_metrics=globals.font_metrics,
              ~syntax=model.editor.syntax,
              ~completion=
                Arms.lazy_completion(
                  ~root=model.editor.root,
                  ~syntax=model.editor.syntax,
                  model.editor.state.zipper,
                ),
              model.editor.state.zipper,
            ),
          ]
          @ (
            switch (model.context_menu) {
            | Some(_) => [
                ContextMenu.view(
                  ~overrides=globals.settings.shortcut_overrides,
                  ~takes,
                  ~inject=perform_from_menu,
                  ~inject_menu=a => inject(ContextMenu(a)),
                  ~syntax=model.editor.syntax,
                  ~info_map=PageStatics.of_cache(model.statics),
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
    /* While waiting draw the same samples the syntax reserved rows for. */
    let sources = model.editor.syntax.sources;
    let dynamics =
      PageStatics.pending(sources.statics) ? sources.dynamics : dynamics;
    let refractor_data =
      RefractorView.mk_data(
        ~owner=model.view_id,
        ~refractors=CachedSyntax.refractor_entries(zipper.refractors),
        ~tail=zipper.refractors.tail_target,
        ~syntax=model.editor.syntax,
        ~indicated=Indicated.for_decoration(zipper),
        ~statics=PageStatics.of_cache(model.statics),
        ~dynamics,
        ~sample_focus=zipper.refractors.sample_focus,
        ~editor_active=selected,
        ~read_only,
        ~visible?,
        ~refractor_rows=model.editor.syntax.refractor_rows,
        (),
      );
    let refractors_model =
      RefractorView.all(
        ~drawer,
        ~proofs,
        ~measured=model.editor.syntax.measured,
        x => inject(Perform(x)),
        signal(MakeActive),
        globals.font_metrics,
        ~core_settings=globals.settings.core,
        refractor_data,
        List.map(~f=fst, zipper.refractors.manuals)
        @ List.map(
            ~f=fst,
            Id.Map.to_alist(zipper.refractors.multis.ephemerals),
          ),
      );
    let projector_data =
      ProjectorView.Model.mk(
        ~owner=model.view_id,
        ~syntax=model.editor.syntax,
        ~indicated=Indicated.for_decoration(zipper),
        ~statics=PageStatics.of_cache(model.statics),
        ~dynamics,
        ~sample_focus=zipper.refractors.sample_focus,
        ~editor_active=selected,
        ~read_only,
      );
    let projectors =
      ProjectorView.all(
        x => inject(Perform(x)),
        signal(MakeActive),
        globals.font_metrics,
        ~core_settings=globals.settings.core,
        ~visible?,
        projector_data,
        model.editor.syntax.projector_list,
      );
    ProjectorView.ViewCache.log_frame();
    /* The nut-menu setting paints what was reused (frozen tint). Pending
     * evaluation highlights are transient progress feedback, so keep them on
     * while the worker is running. */
    let incr_eval_deco =
      incr_eval_overlay_for(
        ~incr_eval,
        ~show=globals.settings.show_incremental_deco || pending_eval_ids != [],
        incr_eval =>
        Highlight.incr_eval(
          ~font_metrics=globals.font_metrics,
          ~syntax=model.editor.syntax,
          ~pending_eval_ids,
          ~show_active_eval,
          ~show_frozen=globals.settings.show_incremental_deco,
          incr_eval,
        )
      );
    let overlays =
      incr_eval_deco
      @ [Node.div(~attrs=[Attr.classes(["code-deco"])], edit_decos)]
      @ [Node.div(~attrs=[Attr.classes(["overlays"])], overlays)]
      @ projectors
      @ refractors_model
      @ Option.value_map(model.rename, ~default=[], ~f=field =>
          [
            RenameField.view(
              ~inject=a => inject(RenameField(a)),
              ~font_metrics=globals.font_metrics,
              model.editor,
              field,
            ),
          ]
        );
    let code_view =
      CodeWithStatics.View.view(
        ~globals,
        ~overlays,
        ~has_displays=
          !List.is_empty(projector_data) || !List.is_empty(refractor_data),
        ~cache_chunks=true,
        ~cull,
        model,
      );

    let loc_and_side = (e: Pointer.Event.t) =>
      FontMetrics.get_goal_and_side(
        ~font_metrics=globals.font_metrics,
        container_target(e.current_target),
        e.loc,
      );
    let loc = e => fst(loc_and_side(e));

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

    let move_or_select = (mouse: Pointer.Event.t, pointer_id: int) =>
      switch (mouse) {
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
        Effect.Many([
          signal(MakeActive),
          inject(Perform(Move(Point(loc(mouse), None)))),
          inject(Perform(Move(Goal(BindingSiteOfIndicatedVar)))),
        ])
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
        let side = snd(loc_and_side(mouse));
        /* Check how many clicks have happened recently
         * and cycle between options on-click */
        switch (click_count mod 3 + 1) {
        | 1 =>
          /* prepare to drag if the mouse moves */
          PointerCapture.set(mouse.current_target, pointer_id);
          Effect.Many([
            signal(MakeActive),
            inject(Perform(Move(Point(loc(mouse), None)))),
          ]);
        | 2 => inject(Perform(Select(Smart(2, side))))
        | 3 => inject(Perform(Select(Smart(3, side))))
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
      /* A click focuses a sibling editor immediately. Its selection
         arrives on the next frame. Keep the listener on each sibling
         so a key in that interval goes to the editor that got the click. */
      if (!selected && !keys_on_focus) {
        Attr.empty;
      } else {
        /* Key.listener (not Key.handler): handler adds its own tabindex(0),
           duplicating this div's tabindex — vdom warns every render */
        Key.listener(~f=key =>
          switch (key.key, zipper.refractors.stepping) {
          | (D("Escape"), Some(_)) =>
            Effect.Many([
              Effect.Stop_propagation,
              Effect.Prevent_default,
              inject(Perform(Probe(HideSteps))),
            ])
          | _ =>
            /* Before the selection arrives, this model's caret is still where
               it was before the click, so it cannot decide a handoff. */
            switch (
              dispatch_key(
                ~takes,
                ~handoff=selected && !keys_on_focus,
                model,
                key,
              )
            ) {
            | Escape(dir) =>
              Effect.Many([Effect.Prevent_default, escape(dir)])
            | Copy =>
              Effect.Many(
                (takes(Perform(Copy)) ? [copy_selection()] : [])
                @ [Effect.Prevent_default, Effect.Stop_propagation],
              )
            | Cut =>
              Effect.Many(
                (
                  takes(Perform(Cut))
                    ? [
                      copy_selection(),
                      inject(Perform(Destruct(Local(Right, ByChar)))),
                    ]
                    : []
                )
                @ [Effect.Prevent_default, Effect.Stop_propagation],
              )
            | Paste =>
              Effect.Many(
                (takes(PasteFromClipboard) ? [paste_from_clipboard()] : [])
                @ [Effect.Prevent_default, Effect.Stop_propagation],
              )
            | Action(action) =>
              Effect.Many([
                Effect.Prevent_default,
                Effect.Stop_propagation,
                inject(action),
              ])
            | Ignore => Effect.Ignore
            }
          }
        );
      };
    Node.div(
      ~attrs=[
        Attr.classes(
          ["cell-item", "code-editor"]
          @ (selected ? ["selected"] : [])
          @ (
            switch (edit_mode) {
            /* An editor that only drops edits does not get this class, which
               turns on the browser's text selection beside Hazel's own */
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
          move_or_select(Pointer.Event.mk(evt), Pointer.Event.id_of(evt))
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
