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
   * outside the undo snapshot) return the model as it was. */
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
      | Some(old_model) when String.equal(old_model, new_model) => {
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
    | Unselect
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

  /* The actions that ask statics what the term at the caret, or a probed one,
   * is. Typing asks too, and makes do with what it has: it is what statics
   * waits for. */
  let reads_term_info = (action: Action.t): bool =>
    switch (action) {
    | Probe(ToggleManual | ToggleAuto | ToggleStatics | StepInto(_) | Pin(_))
    | Introduce
    | Select(Term(Current) | Smart(_))
    | Move(Goal(BindingSiteOfIndicatedVar))
    | Buffer(Set(TyDi)) => true
    | _ => false
    };

  let with_current_statics = (model: Model.t): Model.t => {
    ...model,
    statics:
      CachedStatics.up_to_date(model.editor.state.zipper, model.statics),
  };

  /* The jump for a name token hit by the browser, if its definition can
     be reached in this editor. Shared by hover and modifier-click so they
     cannot disagree. */
  let definition_target = (model: Model.t, cell: Point.t): option(Action.t) => {
    open OptUtil.Syntax;
    let* tile = Measured.tile_at(cell, model.editor.syntax.measured);
    let* () =
      switch (tile.form) {
      | Form.Tok(_) => Some()
      | Form.Compound(_)
      | Form.TokInfix(_) => None
      };
    let model = with_current_statics(model);
    let* info = Id.Map.find(model.statics.info_map, tile.id);
    let* binding_id =
      Language.Statics.Map.own_binding_site_of(model.statics.info_map, info);
    let z = Buffer.buffer_clear(model.editor.state.zipper);
    Option.some_if(
      Option.is_some(Move.jump_to_tile(z, binding_id)),
      Action.Move(Goal(TileId(binding_id))),
    );
  };

  let update =
      (~settings: Settings.t, action: t, model: Model.t): Updated.t(Model.t) => {
    let perform = (action: Action.t, model: Model.t) => {
      let model =
        reads_term_info(action) ? with_current_statics(model) : model;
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
             | Move(move)
             | Select(Resize(move)) =>
               switch (move) {
               | Point(_) => Updated.Never
               /* Every goal names a destination independently of the
                  local stepping rules, so it needs surrounding context. */
               | Goal(_)
               | Start
               | End => Jump
               | Local(_)
               | Line(_)
               | Vertical(_) => Always
               }
             | Select(All) => Never
             | Probe(StepInto(_)) => Jump
             | Select(
                 PointToPoint(_) | Smart(_) | Tile(_) | Term(_) | ToggleFocus |
                 SetFocus(_),
               )
             | Destruct(_)
             | Insert(_)
             | Put_down
             | Buffer(Set(_) | Accept | Clear)
             | Paste(_)
             | Copy
             | Cut
             | Reparse
             | Introduce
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
             | Unselect
             | Structural(_)
             | Probe(
                 ToggleManual | ToggleAuto | ToggleStatics | Pin(_) | RemoveAll,
               ) =>
               Never
             };
           },
         )
      |> pin_step(model)
      |> model_step(action, model);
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
    | DebugConsole(key) =>
      DebugConsole.print(~settings, model, key);
      model |> Updated.return_quiet;
    | ContextMenu(action) =>
      /* the menu offers what can be done with the term at the caret */
      let opens =
        switch (action) {
        | Open => true
        /* the right click */
        | Toggle => !Model.context_menu_is_open(model)
        | _ => false
        };
      let model = opens ? with_current_statics(model) : model;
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

  /* The mouse can be resting on a word when Command goes down or the
     code changes. Keep only its viewport coordinates between renders. */
  module DefinitionHover = {
    type element = Js.t(Dom_html.element);
    let mouse = ref(None);

    /* Chromium rounds mousemove coordinates but preserves pointermove's
       fractional pixels. Only a later render needs to hit-test again. */
    let remember = (evt: Js.t(Dom_html.pointerEvent)) =>
      mouse := Some((evt##.clientX, evt##.clientY));

    let hit_token = (editor: element, target: Js.opt(element)) => {
      open OptUtil.Syntax;
      let* hit = Js.Opt.to_option(target);
      /* The container already has :hover on keydown. A result token
         only becomes a pointer target with the key down, so the browser
         may not give it :hover until the mouse moves again. */
      let* token =
        Js.Opt.to_option(
          hit##closest(Js.string(".code-container:hover .token")),
        );
      /* A projector can contain another editor or a display-only snippet. */
      let* code = Js.Opt.to_option(token##closest(Js.string(".code")));
      let container = container_target(Js.some(editor));
      let* parent = Js.Opt.to_option(code##.parentElement);
      Option.some_if(
        phys_equal(parent, (container :> Js.t(Dom.element))),
        (container, token),
      );
    };

    /* A pixel on a token edge can round into its neighbour. The first
       fragment gives the start even for a multiline label. */
    let token_at = (~font_metrics, editor, target) => {
      open OptUtil.Syntax;
      let* (container, token) = hit_token(editor, target);
      let* rect = Js.Opt.to_option(token##getClientRects##item(0));
      let start =
        FontMetrics.get_goal(
          ~font_metrics,
          container,
          {
            col: Float.to_int(Float.round(Js.to_float(rect##.left))),
            row:
              Float.to_int(
                (Js.to_float(rect##.top) +. Js.to_float(rect##.bottom)) /. 2.,
              ),
          },
        );
      Some((token, start));
    };

    type preview = {
      refresh: (element, Js.opt(element)) => unit,
      clear: unit => unit,
    };

    let preview = (~font_metrics, can_jump) => {
      let marked = ref(None);
      let name = Js.string("ref");
      let mark = next =>
        if (!Option.equal(phys_equal, marked^, next)) {
          Option.iter(marked^, ~f=(token: element) =>
            token##.classList##remove(name)
          );
          Option.iter(next, ~f=(token: element) =>
            token##.classList##add(name)
          );
          marked := next;
        };
      /* Many mousemoves land in the same token. This answer lives
         only for this rendering of this editor. */
      let resolves =
        Memo.general(
          ~hashable=Hashtbl.Hashable.poly,
          ~cache_size_bound=1,
          can_jump,
        );
      let refresh = (editor, target) =>
        mark(
          Option.bind(
            token_at(~font_metrics, editor, target), ~f=((token, start)) =>
            Option.some_if(resolves(start), token)
          ),
        );
      {
        refresh,
        clear: () => mark(None),
      };
    };

    /* Read the hit target after the patch, including on keydown. Cancel
       the pending read on replacement, keyup, blur or unmount. */
    module Hook =
      Attr.Hooks.Make_js_of_ocaml({
        module Input = {
          type t = preview;
          let sexp_of_t = _ => Sexplib0.Sexp.Atom("definition");
          let combine = (_, latest) => latest;
        };
        module State = {
          type t = ref(Dom_html.animation_frame_request_id);
        };
        let schedule = (input, editor) =>
          Dom_html.window##requestAnimationFrame(
            Js.wrap_callback(_ =>
              Option.iter(mouse^, ~f=((x, y)) =>
                input.refresh(
                  editor,
                  Dom_html.document##elementFromPoint(x, y),
                )
              )
            ),
          );
        let init = (input, editor) => ref(schedule(input, editor));
        let on_mount = `Do_nothing;
        let destroy = (input, frame, _) => {
          Dom_html.window##cancelAnimationFrame(frame^);
          input.clear();
        };
        let update = (~old_input, ~new_input, frame, editor) => {
          destroy(old_input, frame, editor);
          frame := schedule(new_input, editor);
        };
      });

    let show = (preview, evt: Js.t(Dom_html.mouseEvent)) =>
      Option.iter(preview, ~f=p =>
        Js.Opt.iter(evt##.currentTarget, editor =>
          p.refresh(editor, evt##.target)
        )
      );
  };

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
        ~font_metrics=globals.live.font_metrics,
        z,
      ),
      Arms.Indicated.term(
        ~refine_sort=
          (id, mold_out) =>
            Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out),
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.live.font_metrics,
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
        ~font_metrics=globals.live.font_metrics,
        z,
      ),
      Highlight.colors(
        ~font_metrics=globals.live.font_metrics,
        ~syntax,
        globals.color_highlights,
      ),
      VarHighlight.view(
        ~measured=syntax.measured,
        ~font_metrics=globals.live.font_metrics,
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
            ~font_metrics=globals.live.font_metrics,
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

  type key_dispatch =
    | Escape(Direction.t)
    | Copy
    | Cut
    | Paste
    | Action(Update.t)
    /* Copy or cut with nothing selected: the key ends here. */
    | NothingSelected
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
    && z.relatives.ancestors == []
    && Option.is_none(neighbor);
  };

  /* Navigation keys that hand focus out of the editor (escaping to a
   * neighboring cell, bouncing from end-of-line into a probe on the row,
   * or entering an adjacent keyboard-focusable projector) apply only from
   * a bare caret. While anything is selected, they fall through to normal
   * editor handling so they collapse (or resize) the selection instead. */
  let bare_caret_handoff = (model: Model.t, key: Key.t): option(key_dispatch) => {
    let z = model.editor.state.zipper;
    if (!Haz3lcore.Selection.is_empty(z.selection)) {
      None;
    } else {
      switch (key) {
      | {
          key: D("ArrowLeft" | "ArrowUp"),
          shift: Up,
          meta: Up,
          ctrl: Up,
          alt: Up,
          _,
        }
          when at_edge(Left, z) =>
        Some(Escape(Left))
      | {
          key: D("ArrowRight" | "ArrowDown"),
          shift: Up,
          meta: Up,
          ctrl: Up,
          alt: Up,
          _,
        }
          when at_edge(Right, z) =>
        Some(Escape(Right))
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
      | { key: D("End"), sys: PC, shift: Up, meta: Up, ctrl: Up, alt: Up, _ }
          when Zipper.linebreak_on(Right, Zipper.generalized_neighbors(z)) =>
        Selection.focus_probe_on_row(model)
        |> Option.map(~f=action => Action(action))
      /* Key.t carries open DOM key name strings, not a closed variant; any
       * other key checks adjacent-projector handoff, then falls through. */
      | _ =>
        ProjectorView.key_handoff(
          model.editor,
          key,
          model.editor.syntax.projector_list,
        )
        |> Option.map(~f=action => Action(Update.Perform(Project(action))))
      };
    };
  };

  /* Pure key-event dispatch for the active code editor: bare-caret
   * navigation handoffs, clipboard shortcuts, then normal editor handling.
   * Extracted from the Vdom listener so arrow-key behavior is directly
   * testable. */
  let dispatch_key = (model: Model.t, key: Key.t): key_dispatch => {
    let sel = model.editor.state.zipper.selection;
    let nothing_selected =
      Haz3lcore.Selection.is_empty(sel) || Haz3lcore.Selection.is_buffer(sel);
    /* 1. Check bare-caret navigation handoffs FIRST.
     *    Keyboard.handle_key_event always returns Some for arrows and End,
     *    so handoffs must be checked before delegation. */
    switch (bare_caret_handoff(model, key)) {
    | Some(result) => result
    | None =>
      /* 2. Cmd/Ctrl + C/X/V, via the clipboard helpers below. */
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
        nothing_selected ? NothingSelected : Copy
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
        nothing_selected ? NothingSelected : Cut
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
      /* Key.t carries open DOM key name strings, not a closed variant; any
       * key other than bare-caret handoffs and clipboard shortcuts goes to
       * normal editor handling. */
      | _ =>
        /* 3. Normal editor key handling:
         *    context menu (capture listener) → Selection → Keyboard */
        switch (Selection.handle_key_event(~selection=(), model, key)) {
        | Some(action) => Action(action)
        | None => Ignore
        }
      }
    };
  };

  let view =
      (
        ~globals: Globals.t,
        ~signal: event => Ui_effect.t(unit),
        ~edit_mode: EditMode.t(Update.t, unit),
        ~overlays: list(Node.t)=[],
        ~lines: bool,
        /* Reserve a cell's left margin when there are no line numbers.
           An inline editor, e.g. a case pattern, has its own padding. */
        ~gutter: bool=false,
        ~cull: bool=false,
        /* for a caller whose `inject` drops edits. Not the class read-only, which
           turns on the browser's text selection beside Hazel's own */
        ~read_only: bool=false,
        ~dynamics: Language.Dynamics.Map.t,
        ~incr_eval: option(Language.EvaluatorState.incr_eval)=?,
        ~pending_eval_ids: Language.EvalWorklist.t=Id.Map.empty,
        ~show_active_eval: bool=false,
        ~expand_selection=?,
        ~shown,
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
      let Printer.{ segment, text, is_whole } = Printer.copied(~shown, z);
      /* Cache for paste reuse only when nothing was trimmed: a trimmed
         sub-token string must re-parse on paste, not round-trip to the
         full segment. */
      let cache_for_paste =
        is_whole && !selection_has_refractors(z.refractors, segment)
          ? Effect.of_sync_fun(
              () => Haz3lcore.Parser.set_segment_cache(Some(segment), text),
              (),
            )
          : Effect.Ignore;
      Effect.Many([cache_for_paste, JsUtil.write_clipboard(text)]);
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
              ~info_map=model.statics.info_map,
              ~elaborated=model.statics.elaborated,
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
              ~font_metrics=globals.live.font_metrics,
              ~syntax=model.editor.syntax,
              ~completion=Arms.lazy_completion(model.editor.state.zipper),
              model.editor.state.zipper,
            ),
          ]
          @ (
            switch (model.context_menu) {
            | Some(_) => [
                ContextMenu.view(
                  ~inject=perform_from_menu,
                  ~inject_menu=a => inject(ContextMenu(a)),
                  ~syntax=model.editor.syntax,
                  ~info_map=model.statics.info_map,
                  ~elaborated=model.statics.elaborated,
                  ~font_metrics=globals.live.font_metrics,
                  ~model=model.context_menu,
                  model.editor.state.zipper,
                ),
              ]
            | None => []
            }
          )
        : [];
    let zipper = model.editor.state.zipper;
    /* never cull a cell that opted out: the range is measured on another
       cell */
    let visible = cull ? globals.live.visible_rows : None;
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
        ~globals,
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
        ~globals,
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
    /* The nut-menu setting paints what was reused (frozen tint). Pending
     * evaluation highlights are transient progress feedback, so keep them on
     * while the worker is running. */
    let incr_eval_deco =
      incr_eval_overlay_for(
        ~incr_eval,
        ~show=
          globals.settings.show_incremental_deco
          || !Id.Map.is_empty(pending_eval_ids),
        incr_eval =>
        Highlight.incr_eval(
          ~font_metrics=globals.live.font_metrics,
          ~syntax=model.editor.syntax,
          ~pending_eval_ids,
          ~visible?,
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
      @ refractors_model;
    let code_view =
      CodeWithStatics.View.view(~globals, ~overlays, ~cull, model);

    let loc_and_side = (e: Pointer.Event.t) =>
      FontMetrics.get_goal_and_side(
        ~font_metrics=globals.live.font_metrics,
        container_target(e.current_target),
        e.loc,
      );
    let loc = e => fst(loc_and_side(e));
    let definition_at = (e: Pointer.Event.t, target) => {
      open OptUtil.Syntax;
      let* editor = Js.Opt.to_option(e.current_target);
      let* (_, start) =
        DefinitionHover.token_at(
          ~font_metrics=globals.live.font_metrics,
          editor,
          target,
        );
      Update.definition_target(model, start);
    };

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

    let move_or_select = (mouse: Pointer.Event.t, pointer_id: int, target) =>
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
      | { button: Left, sys, ctrl, meta, _ }
          when
            Keyboard.primary_modifier(sys, ~meta, ~ctrl) == Pointer.Event.Down =>
        let action =
          switch (definition_at(mouse, target)) {
          | Some(jump) => jump
          | None => Move(Point(loc(mouse), None))
          };
        Effect.Many([signal(MakeActive), inject(Perform(action))]);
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
        | 1
            when
              click_count > 0
              && Option.exists(
                   List.last(model.editor.state.zipper.selection.content),
                   ~f=Piece.is_sequence_separator,
                 ) =>
          /* A fourth click extends the statement to its sequence. */
          MouseState.pointerdown_no_count(loc(mouse));
          inject(Perform(Select(Term(Current))));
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

    let preview =
      switch (edit_mode) {
      | Editable(_) when globals.live.meta_down =>
        Some(
          DefinitionHover.preview(
            ~font_metrics=globals.live.font_metrics, cell =>
            Option.is_some(Update.definition_target(model, cell))
          ),
        )
      | Editable(_)
      | ReadOnly => None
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
                  ~font_metrics=globals.live.font_metrics,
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
        /* This div already has a tabindex. A second one makes vdom warn
           on every render. */
        Key.listener(~f=key =>
          switch (dispatch_key(model, key)) {
          | Escape(dir) => Effect.Many([Effect.Prevent_default, escape(dir)])
          | NothingSelected =>
            Effect.Many([Effect.Prevent_default, Effect.Stop_propagation])
          | Copy =>
            Effect.Many([
              copy_selection(),
              Effect.Prevent_default,
              Effect.Stop_propagation,
            ])
          | Cut =>
            Effect.Many([
              copy_selection(),
              Effect.Prevent_default,
              Effect.Stop_propagation,
              inject(Perform(Destruct(Local(Right, ByChar)))),
            ])
          | Paste =>
            Effect.Many([
              paste_from_clipboard(),
              Effect.Prevent_default,
              Effect.Stop_propagation,
            ])
          /* CodeSelectable drops TAB. Let it reach the next control,
           * including an abbreviated step label. */
          | Action(TAB) when read_only => Effect.Ignore
          | Action(action) =>
            Effect.Many([
              Effect.Prevent_default,
              Effect.Stop_propagation,
              inject(action),
            ])
          | Ignore => Effect.Ignore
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
            | ReadOnly => ["read-only"]
            | Editable(_) => read_only ? ["drops-edits"] : []
            }
          )
          @ (gutter && !display_line_numbers ? ["with-gutter"] : []),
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
        Attr.on_pointerdown_js_of_ocaml(evt => {
          DefinitionHover.remember(evt);
          move_or_select(
            Pointer.Event.mk(evt),
            Pointer.Event.id_of(evt),
            evt##.target,
          );
        }),
        Attr.on_pointerup_js_of_ocaml(evt =>
          toggle_button(Pointer.Event.mk(evt), Pointer.Event.id_of(evt))
        ),
        switch (preview) {
        | None => Attr.empty
        | Some(p) =>
          Attr.many([
            Attr.create_hook(
              "definition-hover",
              DefinitionHover.Hook.create(p),
            ),
            Attr.on_mouseleave_js_of_ocaml(_ => {
              p.clear();
              Effect.Ignore;
            }),
            Attr.on_mouseover_js_of_ocaml(evt => {
              DefinitionHover.show(preview, evt);
              Effect.Ignore;
            }),
          ])
        },
        Attr.on_pointermove_js_of_ocaml(evt => {
          DefinitionHover.remember(evt);
          Effect.Ignore;
        }),
        Attr.on_mousemove_js_of_ocaml(evt => {
          DefinitionHover.show(preview, evt);
          drag_select_or_hover(Pointer.Event.mk(evt));
        }),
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
