open Util;
open Util.WebUtil;
open Haz3lcore;
open Poly;

/* Read-only code viewer with statics, but no interaction. Notably,
   since there is no interaction, the user can see that there is an
   error but cannot select the error for more details. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  /* Context menu state lives in Util.Menu — None = closed, Some({…})
   * holds the selected item index and (unused for the editor menu) the
   * submenu path. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type context_menu_state = Util.Menu.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    // Updated:
    editor: Editor.t,
    /* A web view owns its event handlers, even when two editors have
       the very same program and share measurements. Not persisted. */
    view_id: int,
    context_menu: context_menu_state,
    rename: option(RenameField.t),
    /* Consumed by the calculation immediately following a checked cell edit. */
    checked_edit: bool,
    statics: CachedStatics.t,
    dynamics: Language.Dynamics.Map.t,
  };

  let context_menu_is_open = (model: t): bool =>
    Util.Menu.is_open(model.context_menu);

  let next_view = ref(0);
  let mk =
      (
        ~dynamics=Language.Dynamics.Map.empty,
        ~statics=CachedStatics.empty,
        editor,
      ) => {
    view_id: {
      incr(next_view);
      next_view^;
    },
    editor,
    statics,
    dynamics,
    context_menu: None,
    rename: None,
    checked_edit: false,
  };

  let mk_from_exp =
      (
        ~settings: Language.CoreSettings.t,
        ~inline=false,
        ~root: Sort.t,
        term: Language.Exp.t,
      ) => {
    let seg =
      ExpToSegment.exp_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        term,
        ~settings=ExpToSegment.Settings.of_core(~inline, settings),
      );
    let seg = inline ? seg : PrettySegment.prettify(~root, seg);
    seg |> Zipper.unzip |> Editor.Model.mk(~root) |> mk;
  };

  let get_statics = (model: t) => model.statics;

  let get_cursor_info = (model: t): Cursor.cursor(Action.t) => {
    let info_map = PageStatics.of_cache(model.statics);
    let indicated_piece =
      Indicated.for_decoration(model.editor.state.zipper)
      |> Option.map(~f=({ piece, _ }: Indicated.piece) => piece);
    {
      info: Indicated.ci_of(model.editor.state.zipper, info_map),
      checking:
        if (PageStatics.pending(info_map)) {
          let id =
            Indicated.for_syntax(model.editor.state.zipper)
            |> Option.map(~f=({ piece, _ }: Indicated.piece) =>
                 Piece.id(piece)
               );
          PageStatics.checking(
            ~terms=model.editor.syntax.terms,
            ~id?,
            info_map,
          );
        } else {
          None;
        },
      inspected: Indicated.presented_ci(model.editor.state.zipper, info_map),
      entry_value: Indicated.entry_value(model.editor.state.zipper, info_map),
      implied_hole: Lazy.from_val(None),
      indicated_piece,
      selection: Some(model.editor.state.zipper.selection.content),
      editor: Some(model.editor),
      editor_read_only: true,
      editor_action: x => Some(x),
      undo_action: None,
      redo_action: None,
      contextual_actions: [],
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = Editor.Model.persistent;
  let persist = (model: t) => model.editor |> Editor.Model.persist;
  let to_string = (model: t) => model.editor |> Editor.Model.to_string;
  let unpersist = p => p |> Editor.Model.unpersist |> mk;
};

/* Debounce statics computation during rapid typing. Only one mode is
   active at a time, so a single timer/flag is shared across all modes. */
module StaticsDebounce = {
  let debounce_ms = 225.0;
  let timer_id: ref(option(Js_of_ocaml.Dom_html.timeout_id)) = ref(None);
  let force_on_next: ref(bool) = ref(false);

  let pending = () => timer_id^ != None || force_on_next^;

  /* Call from calculate to get the statics_mode for this cycle.
     schedule_refresh should dispatch the mode's RefreshStatics action. */
  let consume = (~is_edited, ~schedule_refresh: unit => unit): StaticsMode.t => {
    let force_now = force_on_next^;
    force_on_next := false;
    /* a projector commit is one discrete edit: run statics now rather
       than after the typing debounce (livelit drag → result: -225ms) */
    let projector_edit = Util.AgentPulse.projector_commit^;
    Util.AgentPulse.projector_commit := false;
    if (force_now || is_edited && projector_edit) {
      switch (timer_id^) {
      | Some(id) =>
        Js_of_ocaml.Dom_html.window##clearTimeout(id);
        timer_id := None;
      | None => ()
      };
      Force;
    } else if (is_edited && Float.(debounce_ms > 0.0)) {
      switch (timer_id^) {
      | Some(id) => Js_of_ocaml.Dom_html.window##clearTimeout(id)
      | None => ()
      };
      timer_id :=
        Some(
          Js_of_ocaml.Dom_html.window##setTimeout(
            Js_of_ocaml.Js.wrap_callback(() => {
              timer_id := None;
              /* Keep sends waiting until the scheduled refresh is consumed. */
              force_on_next := true;
              schedule_refresh();
            }),
            Js_of_ocaml.Js.float(debounce_ms),
          ),
        );
      Defer;
    } else {
      Normal;
    };
  };
};

module Update = {
  // There are no events for a read-only editor
  type t;

  /* Calculates the statics for the editor. */
  let calculate =
      (
        ~settings,
        ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
        ~tail_probe=false,
        ~is_edited,
        ~statics_mode: StaticsMode.t=Normal,
        ~ctx=?,
        ~stitch,
        ~dynamics: Language.Dynamics.Map.t,
        ~run: Language.Dynamics.run,
        ~is_dynamic_term,
        ~ana=?,
        { editor, statics, view_id, context_menu, rename, checked_edit, _ }: Model.t,
      )
      : Model.t => {
    /* Throttle gate for full statics recompute. Bypass the debounce when probe
     * ids change, else stale info_map probe_targets let IncrEval.reuse_check
     * reuse old probes and a new probe shows ∅ until the next refresh. */
    let probes_differ = CachedStatics.probes_differ;
    /* editor passed as a param so this reads the *new* (post-autoprobe) zipper,
     * not a stale captured one. A recompute first takes the statics the agent
     * tool path OFFERED for this very program (CachedStatics.offered_for),
     * computed there for its error check — one statics pass per tool call
     * instead of several. */
    /* Pass the state at refresh time. Closing over it would keep the
       previous walk even in an undo entry, and chain deferred edits. */
    let do_init = (~previous, editor: Editor.t) =>
      switch (
        ctx == None
        && ana == None
        && !is_dynamic_term
        && Sort.equal(editor.root, Sort.Exp)
          ? CachedStatics.offered_for(~settings, editor.state.zipper) : None
      ) {
      | Some(st) when phys_equal(stitch(st.term), st.term) => st
      | Some(_)
      | None =>
        PerfMetrics.time_statics(() =>
          CachedStatics.init(
            ~previous,
            ~settings,
            ~stitch,
            ~ctx?,
            ~ana?,
            ~is_dynamic_term,
            ~root=editor.root,
            editor.state.zipper,
          )
        )
      };
    /* Probe placement can run the check twice on refresh. Both checks
       answer the same edit. */
    let finishing = !is_edited && CachedStatics.outdated(statics);
    let do_init = (~previous, editor) => {
      let check = () => do_init(~previous, editor);
      finishing ? CachedStatics.finish(previous, check) : check();
    };
    /* An edit's refresh was deferred, and is not coming: undo restored this
     * state after the refresh had run (a pin made while it was waiting). */
    let refresh_missed =
      CachedStatics.outdated(statics)
      && statics_mode == StaticsMode.Normal
      && !StaticsDebounce.pending();
    /* Changing Auto Probe mode needs the new lines before the first run.
       A pending query cannot place them. */
    let refractors = editor.state.zipper.refractors;
    let mode_changed =
      CachedStatics.outdated(statics)
      && (
        switch (autoprobe_mode) {
        | All => !refractors.autoprobe_all
        | Caret => refractors.autoprobe_all
        | Off => !List.is_empty(refractors.autoprobe_target)
        }
      );
    let remote = statics_mode == StaticsMode.Remote;
    let needs_refresh =
      !remote
      && (
        statics_mode == StaticsMode.Force
        || refresh_missed
        || mode_changed
        || probes_differ(editor.state.zipper, statics)
        || is_edited
        && statics_mode != StaticsMode.Defer
      );
    /* Keep the snapshot with the term it produced. History can request
       that very term again before refresh. Outdated tells the inspector
       that the current editor may have a different typing context. */
    let statics =
      checked_edit && !probes_differ(editor.state.zipper, statics)
        ? statics
        : needs_refresh
            ? do_init(~previous=statics, editor)
            : is_edited && !remote
                ? {
                  ...statics,
                  catch_up:
                    Some(
                      (previous, zipper) =>
                        do_init(
                          ~previous,
                          {
                            ...editor,
                            state: {
                              ...editor.state,
                              zipper,
                            },
                          },
                        ),
                    ),
                  requested: CachedStatics.fresh_revision(),
                  touched:
                    PageStatics.touched(
                      ~root=editor.root,
                      editor.state.zipper,
                      statics,
                    ),
                }
                : statics;
    PerfMetrics.record_statics_counts(
      ~recompute=needs_refresh,
      ~mode=statics_mode,
      statics,
    );

    let calculate_editor = (statics, editor) =>
      PerfMetrics.time_syntax(() =>
        Editor.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~tail_probe,
          ~is_edited,
          ~run,
          statics,
          dynamics,
          editor,
        )
      );
    let was_outdated = CachedStatics.outdated(statics);
    let uncalculated = editor;
    let editor = calculate_editor(statics, uncalculated);

    /* Editor.calculate may add/remove probes (autoprobe); re-init statics so
     * probe_targets match. Start from the walk just computed so moving
     * the probe does not also recheck the edit a second time. */
    let refresh_if_differ = (editor: Editor.t, statics) =>
      !remote && probes_differ(editor.state.zipper, statics)
        ? do_init(~previous=statics, editor) : statics;
    let statics = refresh_if_differ(editor, statics);
    /* Auto Probe placed its lines by statics from before an edit, and now they
     * have caught up: place them anew, or the run that starts now would lack
     * the edit's lines and another would follow. */
    let (editor, statics) =
      if (was_outdated && !CachedStatics.outdated(statics)) {
        let editor = calculate_editor(statics, uncalculated);
        (editor, refresh_if_differ(editor, statics));
      } else {
        (editor, statics);
      };
    PerfMetrics.record_syntax_counts(editor.syntax);

    /* refresh only statics.targets against the new refractors (cheap; rest of
     * statics stays valid) */
    let statics =
      is_dynamic_term || remote
        ? statics
        : CachedStatics.with_targets(~settings, editor.state.zipper, statics);
    {
      editor,
      statics,
      dynamics,
      view_id,
      context_menu,
      rename,
      checked_edit: false,
    };
  };
};

module View = {
  // There are no events for a read-only editor
  type event;

  let view =
      (
        ~globals: Globals.t,
        ~overlays: list(Node.t)=[],
        ~has_displays=false,
        /* Explain This constructs a fresh editor at every draw. Only
           the persistent editors in CodeEditable can reuse their nodes. */
        ~cache_chunks=false,
        ~cull=false,
        model: Model.t,
      ) => {
    let {
      editor:
        {
          syntax:
            {
              measured,
              selection_ids,
              shape_map,
              refractor_rows,
              term_data,
              _,
            },
          state: { zipper: z, _ },
          _,
        },
      _,
    }: Model.t = model;
    let info_map = PageStatics.of_cache(model.statics);
    let marks = PageStatics.display_marks(info_map);
    let refine_sort = (id, mold_out) =>
      PageStatics.refine_sort(~info_map, ~id, mold_out);
    let code_text_view =
      div_c(
        "code",
        [
          span_c(
            "code-text",
            Code.view_chunked(
              ~owner=cache_chunks ? Some(model.view_id) : None,
              ~measured,
              ~settings=globals.settings,
              ~shape_map,
              ~refractor_rows,
              ~font_metrics=globals.live.font_metrics,
              ~term_data,
              ~info_map,
              ~buffer_ids=
                Selection.is_buffer(z.selection) ? selection_ids : [],
            ),
          ),
        ],
      );
    /* shared by the error and warning arms (canonical completion
       depends on the segment, which the memo key covers) */
    let completion =
      Arms.lazy_completion(
        ~root=model.editor.root,
        ~syntax=model.editor.syntax,
        z,
      );
    let error_decos =
      Arms.Errors.of_ids(
        ~refine_sort,
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.live.font_metrics,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map,
          ~measured=model.editor.syntax.measured,
          marks.errors,
        ),
      );
    let warning_ids =
      globals.settings.core.display_warnings ? marks.warnings : [];
    let warning_decos =
      Arms.Errors.of_ids(
        ~refine_sort,
        ~is_warning=true,
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.live.font_metrics,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map,
          ~measured=model.editor.syntax.measured,
          warning_ids,
        ),
      );
    let container_classes =
      ["code-container"]
      @ (globals.live.meta_down ? ["meta-down"] : [])
      @ (globals.settings.show_row_lines ? ["show-row-lines"] : [])
      /* the cell the viewport-culling range is measured on
         (JsUtil.code_viewport_geometry) */
      @ (cull ? ["cull-scope"] : []);
    Node.div(
      ~attrs=
        [Attr.classes(container_classes)]
        /* Only projectors and refractors can place offside displays.
           Skip serializing all rows when none made it into the view. */
        @ (has_displays ? [ProbeStagger.row_ends_attr(measured)] : []),
      // errors after warnings to prioritize errors over warnings
      [code_text_view, warning_decos, error_decos] @ overlays,
    );
  };
};
