open Util;
open Haz3lcore;
open Language;
open WebUtil;
open Poly;

/* Read-only code viewer with statics, but no interaction. Notably,
   since there is no interaction, the user can see that there is an
   error but cannot select the error for more details. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  /* Context menu state lives in Util.Menu — None = closed, Some({…})
   * holds the selected item index and (unused for the editor menu) the
   * submenu path. */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type context_menu_state = Util.Menu.t;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    // Updated:
    editor: Editor.t,
    context_menu: context_menu_state,
    statics: CachedStatics.t,
    dynamics: Dynamics.t,
    /* (live info map, live error ids, wall-clock time of the last live pass).
     * The timestamp drives the streaming throttle in Update.calculate. */
    live_typing: Calc.saved((StaticsBase.Map.t, list(Id.t), float)),
    sample_focus: Calc.saved(Language.Sample.Focus.t),
  };

  let context_menu_is_open = (model: t): bool =>
    Util.Menu.is_open(model.context_menu);

  let mk = (~dynamics=Dynamics.empty, ~statics=CachedStatics.empty, editor) => {
    {
      editor,
      statics,
      dynamics,
      context_menu: None,
      live_typing: Calc.Pending,
      sample_focus: Calc.Pending,
    };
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
        term,
        ~settings=ExpToSegment.Settings.of_core(~inline, settings),
      );
    let seg = inline ? seg : PrettySegment.prettify(seg);
    seg |> Zipper.unzip |> Editor.Model.mk(~root) |> mk;
  };

  let get_statics = (model: t) => model.statics;

  let get_cursor_info = (model: t): Cursor.cursor(Action.t) => {
    let info =
      Indicated.ci_of(model.editor.state.zipper, model.statics.info_map);
    let live_typing_info =
      Indicated.ci_of(
        model.editor.state.zipper,
        model.statics.live_typing_info_map,
      );
    {
      info,
      live_typing_info,
      inspected:
        Indicated.presented_ci(
          model.editor.state.zipper,
          model.statics.info_map,
        ),
      implied_hole: Lazy.from_val(None),
      indicated_piece:
        Indicated.for_decoration(model.editor.state.zipper)
        |> Option.map(~f=({piece, _}: Indicated.piece) => piece),
      selected_text:
        Some(
          () => {
            let z = model.editor.state.zipper;
            Printer.selected_text(
              ~indent=" ",
              ~refractors=z.refractors.manuals,
              z,
            );
          },
        ),
      selection: Some(model.editor.state.zipper.selection.content),
      editor: Some(model.editor),
      editor_read_only: true,
      editor_action: x => Some(x),
      undo_action: None,
      redo_action: None,
      error_ids: model.statics.error_ids,
      contextual_actions: [],
    };
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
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
            debounce_ms,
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

  /* While the worker streams partial results, run the live-typing pass at
   * most once per this window; a settled result always runs it (the caller
   * passes ~eval_pending=false once evaluation completes). */
  let live_typing_stream_throttle_ms = 500.0;

  /* Calculates the statics for the editor. */
  let calculate =
      (
        ~settings,
        ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
        ~is_edited,
        ~statics_mode: StaticsMode.t=Normal,
        ~ctx=?,
        ~stitch,
        ~dynamics: Calc.t(Dynamics.t),
        ~eval_pending=false,
        ~is_dynamic_term,
        ~ana=?,
        {
          editor,
          statics,
          live_typing,
          sample_focus,
          context_menu,
          dynamics: _,
        }: Model.t,
      )
      : Model.t => {
    let dynamics_map = Calc.map(dynamics, (d: Dynamics.t) => d.probe_map);

    /* Throttle gate for full statics recompute. Bypass the debounce when probe
     * ids change, else stale info_map probe_targets let IncrEval.reuse_check
     * reuse old probes and a new probe shows ∅ until the next refresh. */
    let probes_differ = (z, statics: CachedStatics.t) =>
      !
        Language.Id.Map.equal(
          (==),
          CachedStatics.probe_ids_of_zipper(z),
          statics.probe_ids,
        );
    /* editor passed as a param so this reads the *new* (post-autoprobe) zipper,
     * not a stale captured one. A recompute first takes the statics the agent
     * tool path OFFERED for this very program (CachedStatics.offered_for),
     * computed there for its error check — one statics pass per tool call
     * instead of several. */
    let do_init = (editor: Editor.t) =>
      switch (
        ctx == None
        && ana == None
        && !is_dynamic_term
        && editor.root == Sort.Exp
          ? CachedStatics.offered_for(~settings, editor.state.zipper) : None
      ) {
      | Some(st) when phys_equal(stitch(st.term), st.term) => st
      | Some(_)
      | None =>
        PerfMetrics.time_statics(() =>
          CachedStatics.init(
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
    let needs_refresh =
      statics_mode == StaticsMode.Force
      || probes_differ(editor.state.zipper, statics)
      || is_edited
      && statics_mode != StaticsMode.Defer;
    /* A deferred edit can change external typing context even when this
       editor's source is unchanged. Implied-hole info must wait for refresh. */
    let statics =
      needs_refresh
        ? do_init(editor)
        : is_edited
            ? {
              ...statics,
              completion: None,
            }
            : statics;
    PerfMetrics.record_statics_counts(
      ~recompute=needs_refresh,
      ~mode=statics_mode,
      statics,
    );

    let editor =
      PerfMetrics.time_syntax(() =>
        Editor.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~is_edited,
          statics,
          dynamics_map |> Calc.get_value,
          editor,
        )
      );
    PerfMetrics.record_syntax_counts(editor.syntax);

    /* Editor.calculate may add/remove probes (autoprobe); re-init statics so
     * probe_targets match. Compared against the statics computed above, so
     * this fires only when calculate itself changed the probe set. */
    let statics =
      probes_differ(editor.state.zipper, statics)
        ? do_init(editor) : statics;

    /* refresh only statics.targets against the new refractors (cheap; rest of
     * statics stays valid) */
    let statics =
      CachedStatics.with_targets(~settings, editor.state.zipper, statics);
    let ctx_init: Ctx.t = Builtins.ctx_init(Some(Int));

    // Track the current sample focus state
    let current_sample_focus = editor.state.zipper.refractors.sample_focus;
    let sample_focus_calc =
      Calc.set(~eq=Sample.Focus.equal, current_sample_focus, sample_focus);

    /* Streaming throttle: while the worker is still evaluating, partial
     * dynamics arrive once per stream slice. Running the live pass (a full
     * Statics.mk) on every slice would swamp the main thread, so within the
     * throttle window we present the streamed dynamics as OldValue — the
     * saved live typing is kept and no pass runs. The settled result always
     * arrives with eval_pending=false, so the final pass is never skipped. */
    let last_live_run =
      live_typing
      |> Calc.get_saved((StaticsBase.Map.empty, [], 0.))
      |> (((_, _, t)) => t);
    let live_throttled =
      eval_pending
      && JsUtil.timestamp()
      -. last_live_run < live_typing_stream_throttle_ms;
    let dynamics_for_live =
      live_throttled ? Calc.make_old(dynamics) : dynamics;

    let live_typing =
      if (settings.live_typing) {
        Calc.Syntax.(
          live_typing
          |> {
            let.calc dyn = dynamics_for_live
            and.calc curr_sample_focus = sample_focus_calc;

            PerfMetrics.time_live_typing(() => {
              let filtered_dynamics =
                Language.Dynamics.filter_by_focus(curr_sample_focus, dyn);

              let (live_typing_info_map, _) =
                Statics.mk(
                  ~dynamics=
                    Language.Dynamics.to_live_typing_map(filtered_dynamics),
                  settings,
                  ctx_init,
                  statics.term,
                );

              let live_typing_error_ids =
                StaticsBase.Map.live_typing_error_ids(
                  ~static_error_ids=statics.error_ids,
                  live_typing_info_map,
                );

              (
                live_typing_info_map,
                live_typing_error_ids,
                JsUtil.timestamp(),
              );
            });
          }
        );
      } else {
        Calc.set((StaticsBase.Map.empty, [], 0.), live_typing);
      };

    let (live_typing_info_map, live_typing_error_ids, _) =
      live_typing |> Calc.get_value;
    let statics: CachedStatics.t = {
      ...statics,
      live_typing_info_map,
      live_typing_error_ids,
    };
    /* Calc.update runs its body exactly when the result is NewValue, so is_new
     * is whether the pass ran, and it is asked before the throttle: a moved
     * sample focus re-runs the pass inside the throttle window. */
    PerfMetrics.record_live_typing_counts(
      ~outcome=
        if (!settings.live_typing) {
          Off;
        } else if (Calc.is_new(live_typing)) {
          Ran;
        } else if (live_throttled) {
          Throttled;
        } else {
          Reused;
        },
      statics,
    );
    {
      editor,
      statics,
      dynamics: Calc.get_value(dynamics),
      live_typing: Calc.save(live_typing),
      sample_focus: Calc.save(sample_focus_calc),
      context_menu,
    };
  };
};

module View = {
  // There are no events for a read-only editor
  type event;

  let view =
      (~globals, ~overlays: list(Node.t)=[], ~cull=false, model: Model.t) => {
    let {
      editor:
        {
          syntax:
            {
              measured,
              selection_ids,
              segment,
              shape_map,
              refractor_rows,
              term_data,
              _,
            },
          state: {zipper: z, _},
          _,
        },
      _,
    }: Model.t = model;
    let info_map = model.statics.info_map;
    let refine_sort = (id, mold_out) =>
      Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out);
    let code_text_view =
      CodeViewable.view(
        ~globals,
        ~measured,
        ~term_data,
        ~buffer_ids=Selection.is_buffer(z.selection) ? selection_ids : [],
        ~shape_map,
        ~refractor_rows,
        ~refine_sort,
        segment,
      );
    /* shared by the error and warning arms */
    let completion = Arms.lazy_completion(z);
    let error_decos =
      Arms.Errors.of_ids(
        ~refine_sort,
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.font_metrics,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map=model.statics.info_map,
          ~measured=model.editor.syntax.measured,
          model.statics.error_ids,
        ),
      );
    let warning_ids =
      globals.settings.core.display_warnings ? model.statics.warning_ids : [];
    let warning_decos =
      Arms.Errors.of_ids(
        ~kind=Warning,
        ~refine_sort,
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.font_metrics,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map=model.statics.info_map,
          ~measured=model.editor.syntax.measured,
          warning_ids,
        ),
      );
    let live_typing_decos =
      Arms.Errors.of_ids(
        ~kind=LiveTypingError,
        ~refine_sort,
        ~font_metrics=globals.font_metrics,
        ~syntax=model.editor.syntax,
        ~completion,
        model.statics.live_typing_error_ids,
      );
    let container_classes =
      ["code-container"]
      @ (globals.meta_down ? ["meta-down"] : [])
      @ (globals.settings.show_row_lines ? ["show-row-lines"] : [])
      /* the cell the viewport-culling range is measured on
         (JsUtil.code_viewport_geometry) */
      @ (cull ? ["cull-scope"] : []);
    Node.div(
      ~attrs=[
        Attr.classes(container_classes),
        /* this editor's line ends, for the per-container offside stagger */
        ProbeStagger.row_ends_attr(measured),
      ],
      // errors after warnings to prioritize errors over warnings
      [code_text_view, warning_decos, error_decos, live_typing_decos]
      @ overlays,
    );
  };
};
