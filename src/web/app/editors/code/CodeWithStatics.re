open Util.WebUtil;
open Haz3lcore;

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
    dynamics: Language.Dynamics.Map.t,
  };

  let context_menu_is_open = (model: t): bool =>
    Util.Menu.is_open(model.context_menu);

  let mk =
      (
        ~dynamics=Language.Dynamics.Map.empty,
        ~statics=CachedStatics.empty,
        editor,
      ) => {
    editor,
    statics,
    dynamics,
    context_menu: None,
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
    /* a member access's label (`a` in `M.a`) reads as the member reference */
    info:
      Indicated.ci_of(model.editor.state.zipper, model.statics.info_map)
      |> Option.map(
           Language.Info.as_member_reference(
             ~info_map=model.statics.info_map,
           ),
         ),
    implied_hole: Lazy.from_val(None),
    indicated_piece:
      Indicated.for_decoration(model.editor.state.zipper)
      |> Option.map(({piece, _}: Indicated.piece) => piece),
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

  [@deriving (show({with_path: false}), sexp, yojson)]
  type persistent = Editor.Model.persistent;
  let persist = (model: t) => model.editor |> Editor.Model.persist;
  let to_string = (model: t) => model.editor |> Editor.Model.to_string;
  let unpersist = p => p |> Editor.Model.unpersist |> mk;
  /* per-item persistence rebuilds the zipper directly (no text or
     sexp parse); the persistent record still supplies the root */
  let unpersist_with = (~zipper: Haz3lcore.Zipper.t, p: persistent) =>
    Haz3lcore.Editor.Model.mk(zipper, ~root=p.root) |> mk;
};

/* Debounce statics computation during rapid typing (StaticsTiming). Only
   one mode is active at a time, so a single timer/flag is shared across
   all modes. */
module StaticsDebounce = StaticsTiming.Make(StaticsTiming.Browser);
/* (^ticket(1018)) the page's first worker request waits for the statics'
   refresh (WorkerClient.hold_first_post) */
WorkerClient.hold_first_post := StaticsDebounce.pending;

module Update = {
  // There are no events for a read-only editor
  type t;

  /* Calculates the statics for the editor. */
  let calculate =
      (
        ~settings,
        ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
        ~tail_probe=false,
        ~proofs=Haz3lcore.AutoProbePerform.NoProofs,
        ~is_edited,
        ~statics_mode: StaticsMode.t=Normal,
        ~compositional=false,
        ~ctx=?,
        /* stack cells: the whole-program item analysis scoped to this
           cell, used instead of a private init on recompute frames */
        ~projected: option(CachedStatics.t)=?,
        ~stitch,
        ~dynamics: Language.Dynamics.Map.t,
        ~is_dynamic_term,
        ~ana=?,
        {editor, statics, context_menu, _}: Model.t,
      )
      : Model.t => {
    /* Throttle gate for a full statics recompute. Reuse keeps the `statics`
     * ref, so CachedSyntax.calculate skips the shape pass (phys-eq).
     * Probe ids are an analysis input: deferring would send this frame's
     * eval a stale map and leave the probe sampleless, so a probe change
     * recomputes now. */
    let probes_differ = (z, statics: CachedStatics.t) =>
      !
        Language.Id.Map.equal(
          (==),
          CachedStatics.probe_ids_of_zipper(z),
          statics.pins,
        );
    /* editor passed as a param so this reads the *new* (post-autoprobe) zipper,
     * not a stale captured one. A recompute first takes the statics the agent
     * tool path OFFERED for this very program (CachedStatics.offered_for),
     * computed there for its error check — one statics pass per tool call
     * instead of several. The offer is a monolithic init, so compositional
     * (per-item) editors compute their own. */
    let do_init = (editor: Editor.t) =>
      switch (
        ctx == None
        && ana == None
        && !is_dynamic_term
        && !compositional
        && editor.root == Sort.Exp
          ? CachedStatics.offered_for(~settings, editor.state.zipper) : None
      ) {
      | Some(st) when stitch(st.term) === st.term => st
      | Some(_)
      | None =>
        PerfMetrics.time_statics(() =>
          editor.root == Sort.Typ
            /* Typ-rooted cells: wrapped-alias statics (real InfoTyp
               entries for the inspector) under the provided ctx */
            ? CachedStatics.init_typ(~settings, ~ctx?, editor.state.zipper)
            : editor.root == Sort.Pat
                ? CachedStatics.init_pat(
                    ~settings,
                    ~ctx?,
                    editor.state.zipper,
                  )
                : editor.root == Sort.TPat
                    ? CachedStatics.init_tpat(
                        ~settings,
                        ~ctx?,
                        editor.state.zipper,
                      )
                    : compositional
                        /* whole-program editors: per-item statics re-analyze
                           only dirty items and skip the monolithic recursion
                           (a stack overflow on large programs) */
                        ? CachedStatics.init_compositional(
                            ~settings,
                            ~stitch,
                            ~root=editor.root,
                            ~shared=editor.syntax.t_cache,
                            ~source=?
                              CachedSyntax.semantic_source(
                                editor.state.zipper,
                                editor.syntax,
                              ),
                            editor.state.zipper,
                          )
                        : CachedStatics.init(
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
    /* (^ticket(721)) a livelit's commit that changed only its model's
       literals: the statics worked out as usual, but the item holding them
       patched rather than analyzed again (ModelPatch, DefStatics.item_patch),
       12 to 28 ms after a slider's step on the Witch slide (run 42826692242) */
    let item_patch =
      is_edited
      && (
        statics_mode == StaticsMode.Normal
        || statics_mode == StaticsMode.Force
        && StaticsDebounce.clean_commit^
      )
      && Option.is_none(projected)
      && !probes_differ(editor.state.zipper, statics)
        ? Haz3lcore.ModelPatch.take(~zipper=editor.state.zipper)
        : Stdlib.Option.None;
    /* A deferred edit can change external typing context even when this
       editor's source is unchanged. Implied-hole info must wait for refresh. */
    let statics =
      needs_refresh
        ? switch (projected, item_patch) {
          | (Some(p), _) => p
          | (None, Some(c)) =>
            Util.BenchMarks.time(
              ~extra=
                () =>
                  Util.BenchMarks.[
                    (
                      "items patched",
                      num(float_of_int(Haz3lcore.DefStatics.items_patched^)),
                    ),
                    ("refused", str(Haz3lcore.ModelPatch.refused^)),
                  ],
              "statics: an item patched",
              () =>
                Haz3lcore.ModelPatch.with_item_patch(c, () =>
                  do_init(editor)
                ),
            )
          | (None, None) => do_init(editor)
          }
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
          ~tail_probe,
          ~proofs,
          ~is_edited,
          statics,
          dynamics,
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
      CachedStatics.with_targets(
        ~settings,
        ~projectors=editor.syntax.projectors,
        editor.state.zipper,
        statics,
      );
    {
      editor,
      statics,
      dynamics,
      context_menu,
    };
  };
};

module View = {
  // There are no events for a read-only editor
  type event;

  /* memo for the code text + error/warning arms, the costliest vdom in the
     app: none of it depends on dynamics, but every streamed result chunk
     re-renders the page. keyed on the physical identity of each input; a
     hit also lets the vdom diff skip by reference. LRU so a stack's cells
     and master all stay resident */
  type memo_entry = {
    m_key: array(Obj.t),
    /* piece count of the keyed segment, for same-editor eviction */
    m_seg_len: int,
    m_nodes: list(Node.t),
  };
  let view_memo: ref(list(memo_entry)) = ref([]);
  /* small cap, and same-length entries evict each other: each key pins a
     whole generation of segment/measured/info_map. equal piece count is a
     cheap "same editor, older generation" proxy; a misfire costs a
     recompute */
  let view_memo_max = 4;
  let key_eq = (a: array(Obj.t), b: array(Obj.t)): bool =>
    Array.length(a) == Array.length(b) && Array.for_all2((===), a, b);

  let view =
      (
        ~globals: Globals.t,
        ~overlays: list(Node.t)=[],
        ~cull=false,
        /* The frame being rendered (None = root editor, Some(sid) =
         * splice sid's sub-editor): error/warning arms are drawn only
         * in the frame that owns their anchor's coordinates. */
        ~frame: option(Id.t)=None,
        model: Model.t,
      ) => {
    let {
      editor:
        {
          /* measured and segment are re-bound below via the accessors:
           * they now live in main_splice, which a sub-editor swaps. */
          syntax:
            {selection_ids, shape_map, refractor_rows, term_data, _} as syntax,
          state: {zipper: z, _},
          _,
        },
      _,
    }: Model.t = model;
    let measured = CachedSyntax.measured(syntax);
    let segment = CachedSyntax.segment(syntax);
    let info_map = model.statics.info_map;
    let buffer_ids = Selection.is_buffer(z.selection) ? selection_ids : [];
    let in_frame = id =>
      CachedSyntax.frame_owns_id(frame, id, model.editor.syntax);
    let warning_ids =
      globals.settings.core.display_warnings ? model.statics.warning_ids : [];
    let key = [|
      Obj.repr(info_map),
      /* not the whole syntax record, which is rebuilt whenever a result
         arrives: the parts of it the arms read (the rest of what they read
         is above). With the record itself in the key, a livelit release
         re-rendered the code three times for nothing. */
      Obj.repr(model.editor.syntax.terms),
      Obj.repr(model.editor.syntax.projectors),
      Obj.repr(model.statics.error_ids),
      Obj.repr(warning_ids),
      Obj.repr(buffer_ids),
      Obj.repr(globals.font_metrics),
      Obj.repr(globals.settings),
      /* None (the root) is immediate, so root hits are unaffected; a
         splice frame's Some is fresh per render, as is its syntax */
      Obj.repr(frame),
    |];
    /* and each splice's segment: which frame owns an id (in_frame) depends
       only on which ids each splice holds. The splices map and each
       splice's measured layout are rebuilt with the syntax whenever a
       result arrives; the segments keep their identity. */
    let key =
      Array.append(
        key,
        Array.of_list(
          List.map(
            ((_, sp: CachedSyntax.splice)) => Obj.repr(sp.segment),
            Id.Map.bindings(model.editor.syntax.splices),
          ),
        ),
      );
    let nodes =
      switch (List.find_opt(e => key_eq(e.m_key, key), view_memo^)) {
      | Some(entry) =>
        view_memo := [entry, ...List.filter(e => !(e === entry), view_memo^)];
        entry.m_nodes;
      | None =>
        let refine_sort = (id, mold_out) =>
          Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out);
        let code_text_view =
          div_c(
            "code",
            [
              span_c(
                "code-text",
                Code.view_chunked(
                  ~measured,
                  ~settings=globals.settings,
                  ~shape_map,
                  ~refractor_rows,
                  ~font_metrics=globals.font_metrics,
                  ~term_data,
                  ~refine_sort,
                  ~statics_ident=Obj.repr(info_map),
                  ~buffer_ids,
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
            ~font_metrics=globals.font_metrics,
            ~syntax=model.editor.syntax,
            ~completion,
            List.filter(in_frame, model.statics.error_ids),
          );
        let warning_decos =
          Arms.Errors.of_ids(
            ~refine_sort,
            ~is_warning=true,
            ~simple_indication=globals.settings.simple_indication,
            ~font_metrics=globals.font_metrics,
            ~syntax=model.editor.syntax,
            ~completion,
            List.filter(in_frame, warning_ids),
          );
        // errors after warnings to prioritize errors over warnings
        let nodes = [code_text_view, warning_decos, error_decos];
        let seg_len = List.length(segment);
        view_memo :=
          [
            {
              m_key: key,
              m_seg_len: seg_len,
              m_nodes: nodes,
            },
            ...Util.ListUtil.truncate(
                 view_memo_max - 1,
                 List.filter(e => e.m_seg_len != seg_len, view_memo^),
               ),
          ];
        nodes;
      };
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
      nodes @ overlays,
    );
  };
};
